# EXISTS via Lateral Join — Summary

**Date:** 2026-09-10
**Status:** implemented and validated (build `20260910T121621`).

As the W3C RDF 1.2 [Working group](https://www.w3.org/groups/wg/rdf-star/) works towards completion of the new SPARQL recommendation,
it is [considering](https://github.com/w3c/sparql-query/issues/156) how to correct the definition of the `EXISTS` operator.
This is a curated summary of the design analysis, the relational model, the lateralisability
decision, the benchmark, and the scope theory behind
an approach to evaluating the `EXISTS` operator as a lateral-join.
In the interest of brevity it omits several sections about implementation details from the document which
accompanied the design and implementation.

---

## Introduction

`EXISTS` is a *correlated sub-query*: the tested graph pattern is evaluated once **per candidate
solution** of the surrounding field, with that row's bindings substituted in, and reduced to a
boolean (an `ASK`). The existing spocq evaluator implements it literally — for each base row it clones
a surrogate task, opens a read transaction, builds a generator, and runs the pattern. The cost is
therefore `≈ |B| × (setup + eval(pattern))`: linear in the base field `|B|`, and multiplied again when
the tested pattern is itself expensive.

That per-row shape is precisely the relational **APPLY** operator (Galindo-Legaria & Joshi,
*Orthogonal Optimization of Subqueries and Aggregation*). Its central result is **decorrelation**: an
APPLY can be rewritten to an ordinary join whenever the correlation variables are *bound* on the inner
side — the inner relation no longer depends on a particular outer row, so it can be materialised once
and combined by a hash/merge join. When some correlation variable is *not* bound inside, no such join
key exists and the operator must stay a per-row APPLY.

SPOCQ, the [Dydra](https://dydra.com) SPARQL processor, already carries this machinery, independently of `EXISTS`,
as two algebra operators, `DEPENDENT` and  `LATERAL`, e.g.
`select * where { ?s ?p ?o } constrain { select { ?s ?p ?o } limit 3 offset 2 }`):

- **`dependent`** — the primary field establishes the dynamic evaluation environment for the
  secondary, combined with **inner-join** (`join`) semantics.
- **`lateral`** — the same, with **left-outer-join** (`leftjoin`) semantics (base rows preserved even
  when the secondary yields nothing).

Both macros expand through a single dispatcher, `macroexpand-dependent-join`, which inspects the
*correspondence* between the primary field and the secondary expression — which shared variables are
bound vs free on the secondary side, and whether the secondary carries grouping/ordering/slicing — and
selects one of three realisations from the `*dependent-join-modes*` table: **`:independent`** (a plain
join — the decorrelated fast path), **`:segment`** (a join interposed with a per-group aggregation),
or **`:constrain`** (the per-row APPLY / SIP, `spocq.e:constrain`). In other words, the decorrelation
decision and its fallback are *already built* and already correct for spocq's general correlated
sub-queries.

The work summarised here reuses that operator rather than adding a parallel one. Because `EXISTS` is
an APPLY, it can decorrelate to a join under exactly the conditions the dispatcher already tests — the
only additions are the relational wrapping `EXISTS` requires that a bare `dependent`/`lateral` does not
supply (semi-join, anti-join, or a boolean flag; projection-to-shared-variables and `DISTINCT`), plus
a compile-time classifier that presents only the provably-safe cases to the join path and leaves
everything else on the existing per-row sub-select. A single feature flag, `*enable-lateral-exists*`
(default on), gates the whole rewrite.

---

## 1. What the implementation already provides

`lateral` (→ `leftjoin`) and `dependent` (→ `join`) macros dispatch via `macroexpand-dependent-join`
to one of three modes, chosen from the **correspondence** between the primary (base) field and the
secondary (dependent) expression:

| Mode | When | Realisation |
|---|---|---|
| **`:independent`** | corresponding variables are all **bound** in the secondary (a BGP/`:bgp` correspondence), no shared **free** variable, no modifier that forces per-group semantics | a plain `(join / leftjoin primary secondary)` — **one** evaluation of the secondary, combined by hash/merge join |
| **`:segment`** | shared bound var + `order`/`slice`/`group` that must apply per group | secondary rewritten to a `segment` aggregation |
| **`:constrain`** | a shared **free** variable (`:free`) — some corresponding var is *not* bound by the secondary | per-row SIP: `compute-extended-task` + reset + rerun the secondary generator for each base solution — the APPLY |

The correspondence axes (`:bgp` shared-bound, `:free` shared-free, `:group`, `:order`, `:slice`) are
precisely the analysis `EXISTS` needs. **`:independent` is the lateral-as-join fast path; `:constrain`
is what `EXISTS` does today.** The mode table therefore already tells us *which `EXISTS` forms can be
lateralised* — the rewrite only has to (a) present the `EXISTS` pattern to it correctly and (b) wrap
the join with the semi-/anti-/flag semantics `EXISTS` requires (`constrain` joins; it does not
project/distinct/default).

---

## 2. EXISTS as a relational operator

For a base field `B` and pattern `P`, the **shared variables** are
`S = vars(B) ∩ (projectedvars(P) ∪ freevars(P))` — the variables of `B` that also lie in `P`'s
*exposed* scope, i.e. that `P` either projects out or references freely. (`freevars(P)` alone is too
narrow: by construction it closes a sub-`SELECT`'s scope — `free(inner) \ projected(inner)` — so it
would miss a projected inner variable that does correspond, the issue-156 case.) A shared variable `P`
*produces* (`∈ projectedvars(P)`) is a join key for the forms below; a *free-only* shared variable is a
correlation parameter supplied per row by substitution (the `:constrain` mode), not a join attribute.
The relational forms:

- `FILTER EXISTS {P}` ≡ **semi-join** `B ⋉ π_S(P)` — keep each `B` row iff ≥ 1 match.
- `FILTER NOT EXISTS {P}` ≡ **anti-join** `B ▷ π_S(P)`.
- `BIND(EXISTS {P} AS ?b)` ≡ `B ⟕ (distinct π_S(P) extend ?f=true)` then `?b = bound(?f) ? true : false`.

Two invariants `EXISTS` imposes that `constrain` does not supply on its own:

1. **Project to `S` and DISTINCT.** `P`'s internal variables must not leak (`EXISTS` introduces no
   bindings). The `DISTINCT` is needed because the *join* realisation is **not** the per-row `ASK`: the
   `ASK`'s short-circuit (stop at the first solution, one boolean per base row) exists only in the
   sub-select. A generic inner `join` instead emits **one output row per matching secondary tuple**,
   and `π_S(P)` is a *multiset* — one entry per solution of `P` — so a base key with `k` matches would
   be duplicated `k`-fold. `distinct(project P S)` (project **then** distinct) restores the semi-join's
   *≤ 1 row per key* cardinality. Example: base `{?p=alice}`, `P = { ?p :knows ?o }`, alice knows two
   people ⇒ `π_{?p}(P) = {(alice),(alice)}` ⇒ a plain join emits alice twice; `distinct` collapses it
   to one.
2. **Boolean-ise via a flag** for the `BIND` and `NOT EXISTS` forms (default-false on no match).

With those, the base↔pattern correspondence selects one of the mode table's three realisations, and
that choice is what the §3 matrix tabulates — the modes differ in *how much of the pattern can be
materialised without reference to a particular base row*:

- **`:independent`** — when the shared variables are all *bound* by the pattern's own matching (or none
  are shared at all), the pattern's solution set is fixed **independently** of any base row, so it can
  be evaluated **once** and combined by an ordinary hash/merge join (or, with no shared vars, a cross
  join). This is the win, and it realises the **Lateralize** and **Uncorrelated** cases.
- **`:segment`** — when such a bound correspondence additionally carries solution modifiers
  (`ORDER`/`OFFSET`/`LIMIT`) or grouping that must apply **per shared-key group**, a plain join would
  apply them globally and change the answer; the modifier semantics force the join to be interposed
  with a per-group aggregation. For `EXISTS` this arises only where an inner `LIMIT`/aggregate could
  alter *existence*, handled conservatively as **Substitute (C8)**.
- **`:constrain`** — when a shared variable is *free* (not bound by the pattern's own matching), there
  is **no join key** on which to materialise the pattern independently: each base solution must supply
  that binding dynamically and the pattern be re-evaluated under it (the APPLY / SIP). That per-row
  dependency is exactly why these forms keep the sub-select — the **Substitute** cases (and any **Substitute (C8)** not proven
  existence-preserving).

---

## 3. Which combinations permit a lateral join

Each `EXISTS` is classified from its **containing** expression: for every variable the pattern
mentions, does it *share scope* with the outer field, and — if so — does the pattern *produce* it (a
join key) or only *reference* it (needs substitution)? The tables enumerate the permutations of
(sub-`SELECT` / no sub-`SELECT`) × (bound / free) × (corresponding / non-corresponding). The outer
field is kept uniform (`?p a :Person ; :age ?a`), and every variable that shares scope across the
`FILTER EXISTS { … }` boundary is shown in **bold** — so it is visible which of the container's
variables reach into the pattern and which do not. Each case is a metadata row (`#`, shared scope `S`,
class) followed by a full-width row — a cell spanning all columns — carrying the query.

**A — no sub-`SELECT`**

<table style="width: 100%; display: table; table-layout: auto;">
<thead>
<tr style="border-bottom-style: double">
<th>
#
</th>
<th>
shared scope <code>S</code>
</th>
<th>
class
</th>
</tr>
</thead>

<tbody>
<tr>
<td>
1
</td>
<td>
{<b>?p</b>} — join key
</td>
<td>
Lateralize
</td>
</tr>
<tr style="border-bottom-style: double;>
<td colspan="3" style="font-family: monospace; white-space: pre; >SELECT <b>?p</b>
  { <b>?p</b> a :Person ; :age ?a .
    FILTER EXISTS { <b>?p</b> :knows ?o } }
</td>
</tr>

<tr>
<td>
2
</td>
<td>
{ }
</td>
<td>
Uncorrelated
</td>
</tr>
<tr style="border-bottom-style: double">
<td colspan="3" style="font-family: monospace; white-space: pre">SELECT ?p
  { ?p a :Person ; :age ?a .
    FILTER EXISTS { ?x :knows ?o } }
</td>
</tr>
<tr>
<td>
3
</td>
<td>
{<b>?a</b>} — substitution
</td>
<td>
Substitute
</td>
</tr>
<tr style="border-bottom-style: double">
<td colspan="3" style="font-family: monospace; white-space: pre">SELECT ?p
  { ?p a :Person ; :age <b>?a</b> .
    FILTER EXISTS { ?q :age ?b . FILTER(?b &gt; <b>?a</b>) } }
</td>
</tr>
<tr>
<td>
4
</td>
<td>
{ } (<code>?z</code> unbound)
</td>
<td>
Uncorrelated
</td>
</tr>
<tr style="border-bottom-style: double">
<td colspan="3" style="font-family: monospace; white-space: pre">SELECT ?p
  { ?p a :Person ; :age ?a .
    FILTER EXISTS { ?q :age ?b . FILTER(?b &gt; ?z) } }
</td>
</tr>
</tbody>
</table>

**B — sub-`SELECT`**
<table  style="width: 100%; display: table; table-layout: auto;">
<thead>
<tr  style="border-bottom-style: double">
<th>
#
</th>
<th>
shared scope <code>S</code>
</th>
<th>
class
</th>
</tr>
</thead>
<tbody>
<tr>
<td>
5
</td>
<td>
{<b>?p</b>} — join key
</td>
<td>
Lateralize
</td>
</tr>
<tr style="border-bottom-style: double">
<td colspan="3" style="font-family: monospace; white-space: pre">SELECT <b>?p</b>
  { <b>?p</b> a :Person ; :age ?a .
    FILTER EXISTS { SELECT <b>?p</b> { <b>?p</b> :knows ?o } } }
</td>
</tr>
<tr>
<td>
5c
</td>
<td>
{<b>?p</b>}, modifier not keyed on <code>S</code>
</td>
<td>
Substitute (C8)
</td>
</tr>
<tr style="border-bottom-style: double">
<td colspan="3" style="font-family: monospace; white-space: pre">SELECT <b>?p</b>
  { <b>?p</b> a :Person ; :age ?a .
    FILTER EXISTS { SELECT <b>?p</b>
                      { <b>?p</b> :knows ?o } ORDER BY ?o LIMIT 3 } }
</td>
</tr>
<tr>
<td>
6
</td>
<td>
{ } (inner <code>?p</code> is local)
</td>
<td>
Uncorrelated
</td>
</tr>
<tr style="border-bottom-style: double">
<td colspan="3" style="font-family: monospace; white-space: pre">SELECT ?p
  { ?p a :Person ; :age ?a .
    FILTER EXISTS { SELECT ?o { ?p :knows ?o } } }
</td>
</tr>
<tr>
<td>
7
</td>
<td>
{ }
</td>
<td>
Uncorrelated
</td>
</tr>
<tr style="border-bottom-style: double">
<td colspan="3" style="font-family: monospace; white-space: pre">SELECT ?p
  { ?p a :Person ; :age ?a .
    FILTER EXISTS { SELECT ?x { ?x :knows ?o } } }
</td>
</tr>
<tr>
<td>
8
</td>
<td>
{<b>?a</b>} — substitution
</td>
<td>
Substitute
</td>
</tr>
<tr style="border-bottom-style: double">
<td colspan="3" style="font-family: monospace; white-space: pre">SELECT ?p
  { ?p a :Person ; :age <b>?a</b> .
    FILTER EXISTS { SELECT ?q
                      { ?q :age ?b . FILTER(?b &gt; <b>?a</b>) } } }
</td>
</tr>
<tr>
<td>
9
</td>
<td>
{ }
</td>
<td>
Uncorrelated
</td>
</tr>
<tr style="border-bottom-style: double">
<td colspan="3" style="font-family: monospace; white-space: pre">SELECT ?p
  { ?p a :Person ; :age ?a .
    FILTER EXISTS { SELECT ?q
                      { ?q :age ?b . FILTER(?b &gt; ?z) } } }
</td>
</tr>
</tbody>
</table>

--------

**What the bolding shows.**
- **Row 5 vs Row 6** is the crux: in 5 the sub-`SELECT` *projects* `?p`, so `?p` shares scope (bold into
  the inner triple) → Lateralize; in 6 the sub-`SELECT` projects only `?o`, so the inner `?p` is a
  *local* variable that merely looks like the outer `?p` — it shares no scope, nothing is bold, and the
  correspondence vanishes → Uncorrelated.
- **Row 6 vs Row 8**: a *bound-but-not-projected* variable is hidden by the boundary (6, not bold), but
  a *free* variable passes through it (8, `?a` bold) — free references reach the enclosing scope;
  matched variables are gated by projection.
- **Row 1 vs Row 5**: identical scope-sharing and identical class — a projected sub-`SELECT` variable
  is exposed exactly like a bare-BGP variable.

The collapse: the sub-`SELECT` axis never changes *what class an exposed correspondence gets*; it only
changes *whether a variable is exposed*. Correspondence is decided on the **exposed** set —
`projected ∩ matched` (a produced, projected variable — a join key) plus `free` (a referenced variable
— a substitution key) — never on the closed inner scope.

**Execution classes** (with the rewrite each compiles to):
- **Lateralize** — the correspondence is a join key present on both sides, so `P` is evaluated once and
  combined by a join. By boolean host: `FILTER EXISTS` → semi-join `dependent(B, distinct(π_S P))`
  (`:independent`); `FILTER NOT EXISTS` → anti-join `lateral(B, distinct(π_S P) extend ?f=true)` +
  `filter(!bound(?f))`; `BIND(EXISTS AS ?b)` or any compound (`&&`/`||`/`!`) → lateralise each
  occurrence to a fresh flag `?f` and evaluate the original boolean over the flags. (Rows 1, 5.)
- **Substitute** — a correspondence exists but only as a *free* variable (referenced, not produced):
  no join key, so the outer value is supplied per row (`:constrain` / the `exists-subquery` sub-select —
  Galindo-Legaria's APPLY). (Rows 3, 8.)
- **Uncorrelated** — no variable shares scope, so `P`'s truth is row-independent: an `ASK` whose value
  could be constant-folded once for the whole field. The as-built rewrite leaves it to the sub-select
  (run per row, but row-independent); the constant-fold is an open optimisation. (Rows 2, 4, 6, 7, 9.)
- **Substitute (C8)** — otherwise Lateralize-eligible, but an existence-altering modifier
  (aggregation / `GROUP BY` / `ORDER…LIMIT` / `OFFSET`) whose key does not cover `S` makes "once,
  globally" differ from "per `S`"; kept as a sub-select unless proven existence-preserving (§3.1).
  (Row 5c.)
- **Nested `EXISTS`** — an `EXISTS` inside `P` on a further-outer variable is handled recursively: the
  outer correspondence lateralises as above and the nested `EXISTS` is classified within `P` by these
  same rules.

**Side conditions on Lateralize** (not captured by the three axes):
- **Nullable base key** — if the corresponding *bound* variable can be left unbound by the outer field
  (e.g. it came via `OPTIONAL`), the join key is absent for some rows and a join diverges from the
  `ASK` (unbound = "no match" to a join, "range freely" to the `ASK`) ⇒ demote to Substitute
  (`%field-nonnullable-variables` guard).
- **Modifier scope** — Row 5c / §3.1.

**Combination rule** (a real `P` mixes several variables): classify each corresponding variable, then
take the most restrictive — any *free*-corresponding variable ⇒ Substitute for the whole `EXISTS`;
else any C8 ⇒ Substitute; else if ≥ 1 join key and the rest uncorrelated ⇒ Lateralize; all-uncorrelated
⇒ Uncorrelated.

**Classifier (as built).** The join keys are `S = (expression-projected-variables(P) ∩
expression-matched-variables(P)) ∩ expression-projected-variables(field)` — the variables `P` both
produces and exposes that also occur in the field. Lateralize iff `S` is non-empty, no *free-only*
corresponding variable exists (`(free(P) \ projected(P)) ∩ field = ∅` — those need substitution),
every `s ∈ S` is always bound by the field (`%field-nonnullable-variables`), `P` carries no
existence-altering modifier (`*lateral-exists-unsafe-operators*` = aggregate/sum/slice/order), and
every inner sub-`SELECT` projects the shared variables it binds. The same exposed set
(`free ∪ (projected ∩ matched)`) is what `macroexpand-exists` carries in as the sub-query's correlated
dimensions, so the Substitute and Uncorrelated paths correlate identically. Boolean position is handled
by splitting the FILTER's top-level conjuncts: a lone `EXISTS` → semi-join (predicate dropped), a lone
`NOT EXISTS` → anti-join, any other position → each lateralisable `EXISTS` replaced by `(bound ?f)`
with the boolean evaluated over flags. Anything not provably lateralisable stays on the sub-select.

### 3.1 C8 in detail — why a bound correspondence is not sufficient under a modifier

The bound/free correspondence answers one question — **is there a join key?** When `P` carries a
modifier (aggregation, `GROUP BY`, `ORDER … LIMIT/OFFSET`), existence depends on a *second, orthogonal*
question: **what is the modifier's scope relative to `S`?** The reference semantics is the correlated
one — `EXISTS` is `P` **evaluated with `S` bound**, so an inner modifier applies *within that correlated
group*. Lateralising evaluates `P` **once, ungrouped by the base**, so the modifier applies to `P` as a
whole. The two agree **iff the modifier's key covers `S`**:

- **Modifier keyed on `S`** (`GROUP BY` key ⊇ `S`, or `ORDER … LIMIT` partitioned by `S`): "global,
  grouped by `S`" = "per-`S` correlated" → existence-preserving (this is the `:segment` mode).
  Lateralisable.
- **Modifier not keyed on `S`** (a *global* `LIMIT`/`OFFSET`, `GROUP BY` on other variables, an
  aggregate/`HAVING` over a group that excludes `S`): global ≠ per-group → **not** existence-preserving
  → `:constrain` fallback.

The trap is a **bound correspondence with a global modifier**: there *are* shared bound variables, but
none appears in the aggregation or sort key, so the modifier is effectively global and lateralising
hands *every* base row the *same* whole-pattern decision while the correct semantics decide per
`S`-value. For example `EXISTS { SELECT (count(?o) AS ?c) WHERE { ?p :knows ?o } HAVING (?c > 5) }`
with no `GROUP BY ?p` counts *all* persons' knows once — a person with 3 knows can ride the global
count to `true`. The as-built classifier is conservative: any select/aggregate/slice/order inside `P`
forces the sub-select.

---

## 4. Benchmark — design and results

**Goal:** show the lateral variant is ~flat in the base-field term while the sub-select path is linear
in `|B|`, that pattern complexity multiplies the sub-select cost but not the lateral one, and that the
fallback cases show no regression.

### 4.1 Dataset and harness
`test/sparql-12/exists/lateral-bench/bench.lisp`: a `foaf:knows` **chain** `p0→p1→…→p(N-1)`, every
person a `foaf:Person` with an `:age`; the base field is `{ ?p a foaf:Person ; :age ?a }`, so
`|B| = N`. The chain makes the single- and multi-hop `EXISTS` true for nearly every row (maximum
per-row work for the OFF path). Each query is run A/B on `*enable-lateral-exists*` and emits one
tab-separated `RESULT` line. Run via `execute-spocq`, one listener at a time. (Sizes were kept modest,
`N ∈ {500, 2000}`, so the whole matrix loads and runs in one interactive session; the loader is
parameterised for larger `N`.)

### 4.2 Query variations
| V | Form | Exercises |
|---|---|---|
| V1 | `FILTER EXISTS { ?p :knows ?o }` (single triple) | Lateralize (semi-join), cheap pattern — isolates per-row **setup** |
| V2 | `FILTER EXISTS { ?p :knows ?o . ?o :knows ?o2 . ?o2 :knows ?o3 }` | Lateralize (semi-join), **complex** — isolates repeated **eval** |
| V3 | `BIND(EXISTS{…} AS ?b)` over the whole field | Lateralize (BIND) |
| V4 | `FILTER NOT EXISTS {…}` | Lateralize (anti-join) |
| V5 | `FILTER( NOT EXISTS{…} \|\| EXISTS{…} )` | Lateralize (compound) |
| V6 | uncorrelated `FILTER EXISTS { ?x :knows ?y }` | Uncorrelated — no benefit |
| V7 | correlated-free (shared var only under an inner FILTER) | Substitute (free) — **fallback**, must show *no regression* |

### 4.3 Metrics
- **wall_ms** — end-to-end wall clock (primary user-visible number).
- **subtasks** — `*exists-subquery-count*`, incremented once per per-row `EXISTS` sub-select
  evaluation. This is the structural metric and is noise-free: a lateralised `EXISTS` leaves it at
  **0** (Θ(1) — one join); the sub-select path increments it once per base solution (**Θ(|B|)**).
- **rows** — result cardinality; ON and OFF must agree (the correctness check).
- **kb** — process bytes consed /1024 (secondary; cross-thread noisy).

### 4.4 Results (build `20260910T121621`)

| V | shape | ON subtasks | OFF subtasks | ON wall (N=2000) | OFF wall (N=2000) |
|---|---|---|---|---|---|
| V1 | semi-join, 1-hop | 0 | N | ~0.3 s | 20 s |
| V2 | semi-join, 3-hop | 0 | N | 0.3 s | 29 s |
| V3 | BIND(EXISTS) | 0 | N | 0.06 s | 20 s |
| V4 | anti-join | 0 | N | 0.06 s | 24 s |
| V5 | compound `‖` (2 EXISTS) | 0 | 2N | 0.2 s | 42 s |
| V6 | uncorrelated (fallback) | N | N | ~parity | ~parity |
| V7 | free-correlated (fallback) | N | N | ~parity | ~parity |

The measured shape matches `T_OFF ≈ |B|·(setup + eval(P))` versus `T_ON ≈ eval(P) + join(|B|, |π_S P|)`:
OFF scales linearly in `|B|` (V1: ~5 s → 20 s for `N` 500 → 2000) while ON stays flat, giving one to
two orders of magnitude speed-up on the lateralisable cases and exactly `0` sub-select evaluations.
V6/V7 keep the sub-select on **both** settings — equal subtask counts confirm the fallback is entered
and the guardrail holds (no regression). Row counts agree ON vs OFF for every variation.

*Caveats.* ON runs first per `(N,V)`, so its cold-cache first query can look slower on a single sample
(the subtask counts, not the wall clock, are the definitive evidence). The σ (selectivity) sweep of the
original design (V8) was not run — the chain fixes σ ≈ 1, the worst case for the OFF path.

The benchmark also **surfaced and fixed a real optimisation gap**: only the *first* `EXISTS` in a
compound (`||`) or in multiple `BIND(EXISTS)` was lateralising, because once the first wrapped the
field in a `lateral` form the next classification called `%field-nonnullable-variables` on that
wrapper, which lacked a case and returned nil, failing the always-bound guard. Adding `lateral`
(primary side) and `dependent` (both sides) cases fixed it — V5 went from `1998` to `0` sub-select
evaluations ON. Correctness held throughout (rows always agreed).

### 4.5 Cross-implementation baseline (`baseline.sh`)

Every SPARQL engine evaluates `EXISTS` as a correlated sub-select, so the OFF numbers above are a
*portable* baseline: running the same datasets and queries on another implementation measures its
equivalent of `*enable-lateral-exists* = NIL`. `test/sparql-12/exists/lateral-bench/baseline.sh`
provides that harness with no spocq dependency — it speaks the SPARQL 1.1 Protocol
(`POST application/sparql-query` / `application/sparql-update`, `text/csv` results) over `curl`, so it
runs against Fuseki, GraphDB, Virtuoso, rdf4j, and the like.

It **presumes the three repositories already exist** as endpoints (it does not provision), then for
each it (re)loads the dataset and times every query, emitting tab-separated
`RESULT <repo> <tag> <run> <time_s> <rows>` (`time_s` = `curl`'s `%{time_total}`; `rows` = result
cardinality, for agreement checking). The datasets and query sets mirror the in-image tests:
`exists-ctx` (the 4-person `context-test` data), `exists-lateral` (the `lateral-fallback` chain + ages),
and `exists-bench` (the parameterised chain of `N` + ages, batched at 500 as in `bench.lisp`). Only
`exists-bench` scales with `N`; the other two are the correctness datasets and time near zero.

```sh
CTX_QUERY=http://host/exists-ctx/query        CTX_UPDATE=http://host/exists-ctx/update \
FB_QUERY=http://host/exists-lateral/query     FB_UPDATE=http://host/exists-lateral/update \
BENCH_QUERY=http://host/exists-bench/query    BENCH_UPDATE=http://host/exists-bench/update \
N=2000 REPEAT=3 ./baseline.sh > baseline.tsv
```

Knobs (all environment-overridable): `N` (bench size = `|B|`), `REPEAT` (timed runs per query),
`LOAD=0` (skip reloading), `CLEAR=0` (keep existing data instead of `CLEAR ALL`), `TIMEOUT` (per-request
cap). Defaults are Fuseki-style endpoint URLs and `N=2000`. If a server needs the form-encoded
(`?query=…`) style or a Graph-Store upload rather than direct protocol POSTs, only the two helper
functions `run_query()` / `load_update()` at the top need adjusting. Comparing another engine's
`exists-bench` rows against §4.4's OFF column places its native `EXISTS` on the same axis as the spocq
sub-select path; the spocq ON column is the lateral-join improvement over that shared baseline.

---

## 5. Variable scope — the classifier as a meet of form-local contracts

The SPARQL Recommendation defines visibility through the *in-scope variables* of a graph pattern: an
**inherited**, whole-tree property — to decide whether `?x` is usable inside an `EXISTS` you trace the
nesting above and around it. That is the wrong direction for a compiler. The classifier here uses the
dual, **synthesized** (bottom-up, form-local) view: every algebra form publishes a scope *contract*
computed from its children alone, and the `EXISTS` decision is the **meet** of two such contracts — the
covering solution field's and the tested pattern's — over their shared variables. There are exactly
four contracts, each realised by one existing helper:

| Contract (per variable) | Helper | Local rule examples |
|---|---|---|
| **exports** (a column of my result) | `expression-projected-variables` | `bgp` exports every triple var; `project`/`select` export *only the projection list* (a hard boundary); `join`/`union` the union; `leftjoin` left ∪ right |
| **totally binds** (never unbound in any of my rows) | `%field-nonnullable-variables` | `bgp`/`join`/`dependent` total; `leftjoin`/`lateral`/`minus` total only on the **left**; `union` total only on the **intersection** |
| **binds by matching** (a value from data, not an expression) | `expression-matched-variables` | triple positions bind; `FILTER`/`BIND` expressions do **not** |
| **references** (a free occurrence, not closed) | `expression-free-dimensions` | a var used only in a `FILTER`/value expression, or a triple var not otherwise bound |

`EXISTS` is **not** a scope construct: it does not import outer variables by a special rule. It
evaluates its pattern `P` in the *composition* of the field's export contract with `P`'s own local
contracts. For each shared `s ∈ freevars(P) ∩ exported(field)` the rewrite asks two purely local
questions — one of the field, one of `P` — and takes their meet:

- field **totally-binds** `s` *and* `P` **binds-by-matching** `s` ⇒ `s` is a join key present on both
  sides; `P`'s solution set for `s` is fixed independently of any outer row ⇒ **lateralise (join)**
  (Lateralize).
- `P` only **references** `s` (`s ∉ matched(P)`) ⇒ inside `P`, `s` has no value except the one injected
  from the outer row; no join key ⇒ **fall back (APPLY / sub-select)** (Substitute).
- field only **partially binds** `s` (nullable, e.g. from `OPTIONAL`) ⇒ an absent key means "no match"
  to a join but "range freely" to the `ASK` — the contracts disagree ⇒ **fall back**.
- `P` contains an inner sub-`SELECT` bearing an existence-altering **modifier**
  (aggregation / `GROUP BY` / `ORDER…LIMIT` / `OFFSET`) whose group differs from `S` ⇒ per-group
  existence ≠ whole-pattern existence ⇒ **fall back** (Substitute (C8)).

A sub-`SELECT` is *not* itself a reason to fall back on `s`. A sub-`SELECT`'s only scoping effect is to
**hide the variables it does not project**: those become local and shadow any same-named outer variable,
so they are simply not shared. A variable the sub-`SELECT` *does* project passes through unchanged and
correlates **exactly as a bare BGP binding it would** — `{ ?s :p ?o }` and `{ SELECT ?s { ?s :p ?o } }`
are identical on `?s`. The projection boundary changes *which* variables are shared, not whether a
shared one lateralises; the only lateralisation obstacle a sub-`SELECT` adds is the modifier above.

Getting this right required keying correspondence on the **exposed** set — a variable the pattern
*produces and projects*, `projected ∩ matched` — rather than on its **free** variables. `free-vars`
deliberately closes a sub-`SELECT`'s scope (`free(inner) \ projected(inner) = ∅`), so an early version
that computed `shared` (and, in `macroexpand-exists`, the carried-in `referenced-dimensions`) from
`free-vars` missed a sub-`SELECT`'s projected `?p` and evaluated `EXISTS { SELECT ?p {…} }`
*uncorrelated* (true for all rows). Both sites now use `free ∪ (projected ∩ matched)`, so such a
variable correlates — spocq takes the *correlated* reading of [issue&nbsp;156](https://github.com/w3c/sparql-query/issues/156) — and a plain projected sub-`SELECT` lateralises like any bound-correlated
pattern. (`projected` without `matched` — an `extend`/`VALUES` binding — is excluded, so the outer value
never clobbers a variable the pattern rebinds.) A sub-`SELECT` bearing an *existence-altering modifier*
still falls back conservatively (`*lateral-exists-unsafe-operators*`), pending the §3.1 test that
separates an `S`-keyed `GROUP BY`/partition — safe — from a global modifier — unsafe.

So the whole §3 classification collapses to a single sentence: *lateralise `s` iff both sides' local
contracts agree it is a total, matched, unshadowed binding; otherwise the sub-select supplies it
dynamically.* The Recommendation's inherited in-scope set is the transitive closure of the `exports`
contracts, but the classifier never needs the closure — correlation is a property of the **one**
boundary between the field and `P`, i.e. `expression-projected-variables` / `%field-nonnullable-variables`
(field side) meeting `expression-matched-variables` / `expression-free-dimensions` (pattern side). A
consequence made concrete by the benchmark: because the rewrite's own `lateral`/`dependent` wrappers
are themselves forms with a nonnullable contract (`lateral` → left side, `dependent` → both), a second
`EXISTS` in the same compound classifies against the already-wrapped field with no special casing.

---

## §F. Formal semantics — execution modes as DEEP INJECTION variants

The three execution modes admit formal definitions in the notation of the W3C SPARQL Working Group's
*Defining the DEEP INJECTION approach for EXISTS*: **Substitute** is that note's **ONCE** family,
**Lateralize** its **OVERALL** family specialised to the produced join keys, and **Uncorrelated** the
shared `S = ∅` degeneracy. The classification is a **with-PROJECTION** deep injection (the correlated,
issue-156 reading of scope). The self-contained write-up — for posting adjacent to the W3C note — is
`exists-lateral-join-deep-injection-modes.md`; its core is reproduced here.

**Notation.** `μ`,`μ'` solution mappings, `μ₀` empty (`dom(μ₀)=∅`), `Ω` a multiset; `μ ~ μ'` compatible;
`μ|_X` restriction, `π_X` projection; `Ω ⋉ Ω'` / `Ω ▷ Ω'` semi-/anti-join. `eval(D(G),E,μ_ctx)` = ONCE
injection (each BGP ↦ `Join(Ω_BGP,{μ_ctx})`); `eval(D(G),E,Ω_ctx)` = OVERALL; `eval(D(G),E,{μ₀})` =
uncorrelated. For pattern `P`→`E`: `proj(P)`, `match(P)`, `free(P)`. Base field `B`,
`Ω_ctx = eval(D(G),B,{μ₀})`.

**Definition C — correspondence (with PROJECTION).**
```
S  = vars(B) ∩ (proj(P) ∪ free(P))     -- shared variables
S⁺ = vars(B) ∩ (proj(P) ∩ match(P))    -- join keys (produced and exposed)
S⁻ = S \ S⁺                            -- substitution parameters (free-only)
```
`total(S⁺,B)`: every `s∈S⁺` bound in every `μ∈Ω_ctx`. `safe(P)`: no existence-altering modifier whose
group key fails to cover `S⁺` (aggregation / `GROUP BY` / `ORDER…LIMIT` / `OFFSET`).

**Definition S — SUBSTITUTE (≡ ONCE).** `S⁻≠∅` ∨ `¬total(S⁺,B)` ∨ `¬safe(P)`. Per `μ∈Ω_ctx`:
```
exprS(μ,D,G) = 'true'^^xsd:boolean  if eval(D(G),E,μ|_S) ≠ ∅ ; 'false' otherwise
```
(the ONCE definition, injecting `μ|_S`; operationally the per-row sub-select / APPLY).

**Definition L — LATERALIZE (≡ OVERALL, projected to `S⁺`).** `S⁻=∅ ∧ S⁺≠∅ ∧ total(S⁺,B) ∧ safe(P)`:
```
Ω_P          = eval(D(G),E,{μ₀})        -- one evaluation
K            = distinct( π_{S⁺}(Ω_P) )
exprL(μ,D,G) = 'true' if ∃μ'∈Ω_P with μ ~ μ'  ( ≡ μ|_{S⁺} ∈ K ) ; 'false' otherwise
```

**Definition U — UNCORRELATED (degenerate).** `S=∅`:
```
exprU(μ,D,G) = 'true' if eval(D(G),E,{μ₀}) ≠ ∅ ; 'false' otherwise    -- constant in μ
```

**Mode selection.**
```
mode(B,P) = LATERALIZE   if S⁺≠∅ ∧ S⁻=∅ ∧ total(S⁺,B) ∧ safe(P)
          = UNCORRELATED if S=∅
          = SUBSTITUTE   otherwise
```

**Equivalence.** With `exprONCE(μ) = [eval(D(G),E,μ) ≠ ∅]`: **(S)** `exprS ≡ exprONCE` since `S` is exactly
the variables of `μ` that `eval` can inject, so `eval(D(G),E,μ|_S)=eval(D(G),E,μ)`; **(L)** if `S⁻=∅ ∧
total(S⁺,B)` then `eval(D(G),E,μ)≠∅ ⇔ ∃μ'∈Ω_P, μ'|_{S⁺}=μ|_{S⁺}`, so `exprL ≡ exprONCE` — and both
side conditions are tight (a free `S⁻` variable constrains injected-but-not-global evaluation; an unbound
`S⁺` key ranges freely under injection but matches nothing under a join); **(U)** `μ|_∅=μ₀` injects
nothing. So `mode(B,P)` always computes the reference `EXISTS` value and only selects the sound, cheapest
realisation.

**Boolean host (orthogonal to mode).** `FILTER EXISTS P` = `Ω_ctx ⋉ K`; `FILTER NOT EXISTS P` =
`Ω_ctx ▷ K`; `BIND(EXISTS P AS ?b)` / compound = `extend( Ω_ctx ⟕ (K extend ?f=true), ?b, bound(?f) )`
over fresh flag(s), the original boolean evaluated over the flags. Substitute/Uncorrelated use
`exprS`/`exprU(μ)` directly.

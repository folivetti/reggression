# Changelog for reggression

## 2.8.1

### Insert idempotency and round-trip closure for parameterized expressions

- Inserting the same expression string twice now returns the same e-class
  (`insert-check` reports `EID,1` the second time) for expressions with any
  number of parameters. Previously every parameterized re-insert created
  duplicate e-classes (the content-address index was mislabeled and the lookup
  missed), hiding the discovery class from reverse eqsat moves.
- **Parameter-preserving insert**: `insert`/`insert-check` accept an algorithm
  suffix `-PARAMS` (e.g. `TIR-PARAMS`), Python `dbInsert(..., relabel=False)` /
  `insert(..., relabel=False)`, Julia `db_insert!(reg, expr; relab=false)`.
  In this mode `t<N>` is exactly `Param N`, no per-occurrence relabeling:
  repeated `tN` labels stay shared (`t0 + t0` is one parameter with
  multiplicity two) and every form printed by `getNExprs` can be re-inserted
  verbatim into its own e-class (round-trip closure for neutral moves).
- `getNExprs` output layout is now a deterministic function of the tree:
  the children of every sum/product print in a canonical structural order
  instead of e-class creation order, so `(x0 + x1)` and `(x1 + x0)` share one
  class *and* print identically. `permutations` mode still lists the other
  orderings (natural order first).
- Requires `srtree >= 3.1.0.1` and `srtree-db >= 0.1.5.2` (the corresponding
  e-graph and storage fixes).
- New end-to-end acceptance script `tests/test_insert_roundtrip.py`.


## 2.8.0

### Maximum expression size for `getNExpressions` (`maxlen`)

- New `maxlen` argument (CLI token `maxlen=NNN`, Python `getNExpressions(...,
  maxlen=)`): enumerates only expressions up to the given size and prunes
  larger ones *during* the enumeration, so long (e.g. cycle-spliced) variants
  neither appear in the output nor consume the row budget. Size counts the
  printed symbols of the expression: every variable, parameter and numeric
  constant, every operator, and division as a single operator (including the
  printed `1` of a leading `(1 / z)` factor). Permutation variants are
  re-checked too.

### Robust and fast enumeration on rule-rewritten graphs

- `getNExprs` retries merged-away e-class ids at their canonical root
  (rules like `t0 -> square(t0)` absorb heavily-referenced classes and
  orphan the ids stored in parent e-nodes); previously the whole enumeration
  silently came out empty.
- The enumeration work is bounded by a global expansion budget split into
  equal slices per e-node and per child (cycle e-nodes added by rules can no
  longer starve the natural trees), with per-call page and canonical caches;
  dense/cyclic rule graphs complete in seconds instead of minutes. The depth
  cap is consumed per nesting level (sibling e-nodes share their level).
- E-nodes are enumerated cost-best first.

### `asDiv` rendering

- Consecutive `Recip` factors chain as repeated division
  (`(x0 / t0) / (x1 ^ 2.0)` instead of `(x0 / t0) * (1 / (x1 ^ 2.0))`); a
  single division unit is not double-wrapped.

### User rules

- Bare-wildcard rule sources (e.g. `v0 -> v0*v0/v0`) now match every e-class
  (srtree 3.1); previously they silently matched nothing.
- Fixed constant folding erasing parameter structure at insertion, so
  rewrite targets like `recip(t0) * ...` are no longer silently folded back
  (srtree 3.1).

Depends on `srtree >= 3.1` and `srtree-db >= 0.1.5.1`.

## 2.7.0

### Rest patterns in user rules (`...`)

- Rule patterns support `...` matching the remaining factors/summands of a
  product/sum of any arity (e.g. `exp(v1) * ... -> recip(exp(negate(v1))) * ...`
  rewrites the `exp` factor inside any product). Required for expressions like
  `t0 * exp(...)/x1`, whose product is a flat 3-factor multiset that a
  two-factor pattern cannot match (n-ary matching is exact-multiset).

### Rule parsing correctness

- Requires `srtree >= 3.0.2.0`: user rules no longer silently truncate on
  parse errors (a rule with an unknown function, e.g. `negate(v1)` before
  this release, could quietly become a different — unsound — rule and hang
  eqsat), and `negate`/`neg` are available in the rule vocabulary.

### getNExpressions sum/mul permutations

- `getNExprs FILE DATASET N EID [off|permutations]` (Python
  `getNExpressions(eid, n, permutations=...)`; CLI `getNExprs N id [...]`)
  can display the orderings of the children of every `+` and `*` node, natural
  order first (up to 1000 rows per expression).
- `getNExprs` (DB-native) now enumerates up to N *distinct* expressions
  equivalent to the e-class by crossing the e-node alternatives of its
  sub-classes (`extractNFromDB`), instead of one tree per root e-node — so
  rewritten equivalents are visible from the root e-class.
- `getNExprs` display options (Python `getNExpressions(..., asDiv=, asSqr=)`):
  `div` renders Recip factors inside products as division, paired with the
  factor before them (`Mul[x, y, Recip z]` shown as `x * (y / z)`,
  `Mul[x, Recip z, y]` as `(x / z) * y`, `Mul[Recip z, x, y]` as
  `(1 / z) * x * y`) so permuted orderings stay distinct; `sqr` renders
  squares as `SQR(x)` instead of `(x ^ 2.0)`. Division chains are
  parenthesized like any compound (`t0 ^ (t1 * (SQR(x0) / SQR(x1)))`), so
  nested renderings are unambiguous.

## 2.6.0

### User-supplied equivalence rules

- `eqsat` / `eqsat-frontier` (and the Python `eqsat`, `dbEqSat`,
  `dbEqSatFrontier` methods) accept a rule set specification: a builtin name
  (`default`, `params`, `simple`, `constant`, `basic`, `fun`, `merge-only`),
  `@FILE` with one rule per line (`#` comments), or inline rules separated by
  `;` (e.g. `"x + 0 -> x; log(exp(x)) <=> x"`). Rules are written as
  `lhs -> rhs` (also `=>`), `lhs <=> rhs` (also `==`), with optional
  conditions on the matched wildcards (`x / x -> 1 | isNotZero(x)`); invalid
  specs and rules are rejected with helpful messages.
- New Python method `dbEqSat(fname, iterations, ruleset, fitDb)`: full
  out-of-core re-saturation against a stored e-graph. `eqsat(n, ruleset=...)`
  gained the `ruleset` parameter. CLI: `eqsat N [RULES]`.
- `parsePat` now uses `srtree`'s `Text.ParseRule`; pattern variables can also
  be written as single letters (e.g. `x + 0`).
- Requires `srtree >= 3.0.1.0`, `srtree-db >= 0.1.5.0`.

## 2.5.1

### Split-DB fixes

- `persist`, `load`, `push-fit`, `refresh-fitness`, `eqsat`,
  `eqsat-frontier`, and `insert` now honor a separate `fitPath` and use the
  structure-only load/save APIs (`loadGraphLazyNoFit`, `saveGraphStructure`,
  `pushFitSplit`) when the fit DB is a different file.
- Fit-DB access uses `getOrCreateDatasetFit`, so fit DBs no longer gain egraph
  structure tables.

### Pattern extraction

- New DB-native `pattern-instances` command and Python
  `Reggression.patternInstances(...)`: enumerate
  `(RootId, RootExpression, RootSize, Pattern, PatternSize, PatternCount)` rows
  for a roots file, top-N roots, or all canonical e-classes.
- New `getAllPatternsOnTreeBounded`: prunes patterns larger than `maxSize`
  during enumeration, avoiding combinatorial memory blowups on large or
  repetitive trees. `pattern-instances` supports both `minSize` and `maxSize`.
- New `patternToString` pretty-printer; `distribution-pattern` and
  `extract-pattern` now print `x0 + v0`-style patterns instead of constructor
  syntax. Parameters are canonicalised with `relabelParams` before pattern
  enumeration.
- Requires `srtree-db >= 0.1.4.0`.

## 2.5.0

### New Features

- New `getENodeInfo(eid)` Python method and `getENodeInfo` command: list every
  e-node of a class as `(Symbol, Arity, Cost)` from the SQLite database. Costs
  reuse stored class costs when available and otherwise recurse through each
  class's best e-node, with cycle/depth guards.

### Fixes

- **Avoid intermittent GHC crashes when both FFI bindings are used**: importing
  `eggp` after a reggression query could abort the process (`ARR_WORDS object
  entered` / SIGSEGV), because GHC supports only one RTS per process and the
  second `_binding` was `dlopen`'d after the RTS had run. `reggression` now
  best-effort preloads the sibling package's shared library at import time
  (`_preload_peer_ffi`), making the Python import order irrelevant.
- **Fixed a memory leak in the SWIG binding**: strings returned by
  `unsafe_hs_reggression_version` / `unsafe_hs_reggression_run` are now freed
  after SWIG copies them (`%newobject` / `newfree` typemap), instead of leaking
  the whole result buffer on every call.

## 2.4.1

### Profile-likelihood prediction intervals

- New `predictionPlot(eid, ...)` and `predictionData(eid)` methods, backed by a
  new `prediction-data` command. `profilePlot` is again theta-profiles plus
  pairwise contours only; plotting profiles no longer triggers the prediction
  computation.
- `predictionCSV` supports multi-variable models: x0 is varied over its
  observed range while the other variables are held at their training mean.
- Falls back to the Laplace approximation when the prediction profile cannot be
  built (`Param 0` appears in both operands of a binary node), detected by
  `canInvertParam0`; the CSV reports which method was used.

### Fixes

- `profilePlot`: one subplot per `(theta_i, theta_j)` pair (previously all
  contours were drawn into a single axes and overlapped for >2 parameters).
- `prepTreeTheta`: no longer crashes on parameter-free classes with a stale
  stored theta (`maximum []`).
- `profile-data` sections are selected by header, so a missing section cannot
  shift the profile/contour parsing.
- 1-parameter models can be profiled (`profile-data` parameter guard relaxed).

### CI command wiring

- `top`/`pareto`/`top-pattern` accept `with ci [data FILE]`; the session loss
  is threaded into the CI computation and mapped to a distribution.
- `report`/`optimize` strip the `with`/`ci` tokens before reading the loss.

- Requires `srtree >= 3.0.0.6` and `srtree-db >= 0.1.3.3`.

## 2.4.0

### Split-DB Architecture Fixes

- **DBImport**: writes fit data to the fit DB in split-DB mode; report/optimize loss consistency
- **DBInsert**: ensures egraph schema before insert; reorders `recordExpressionIndex` after `saveGraph`
- **DBInsert**: seeds an empty paged graph when the DB has no e-graph yet
- **Insert**: added equation-format/algorithm argument

### DBReport Improvements

- **DBReport**: fills Test Fitness column
- **DBReport**: fills Test column from a separate test-data path
- **DBReport**: emits a CSV like the in-memory Report (Id/Expr/Numpy/Nodes/params/Fitness/MSE/R^2/nll/DL) + CI rows

### DBOptimize Fixes

- **DBOptimize**: passes dataset name AND data path separately so fitness lands in the right dataset
- **DBOptimize**: derives dataset name from its basename

### Bug Fixes

- Fixed `egg.insert` crash on empty DB: defensive `putEOL` + default temp DB
- Fixed issue #38

### Profile-Data / Prediction Intervals

- **`profile-data`/`profilePlot`**: smooth 50-point grid profile
  (`gridProfileCSV`) with adaptive range, replacing the sparse per-parameter
  walk output
- **Profile-likelihood prediction interval**: for single-variable models,
  `predictionCI` in PROFILE mode (with Laplace fallback) builds a prediction
  interval for new observations using the residual sigma; a `usedProfile` /
  method marker reports which method was used

### Dependencies

- Updated dependency: srtree >= 3.0.0.4, srtree-db >= 0.1.3.0

## 2.3.0

### DB-Only Session (major feature)

- **DB-backed `Reggression` constructor**: `Reggression("data.csv", db="egraph.db", fitDb="fit.db")` operates entirely through SQLite — no tempfile, no binary serialization, no in-memory EGraph state. All queries go directly to SQLite.
- **In-memory-free architecture**: When `db` is set, no `.egraph` tempfile is created, no `Data.Binary` serialization occurs, and no EGraph state is held between calls. The Haskell side dispatches to `regressionDB` which opens its own SQLite connections per command.
- **All Python methods route to DB-native commands** in DB mode: `top`, `pareto`, `report`, `optimize`, `eqsat`, `insert`, `subtrees`, `getNExpressions`, `getNEclasses`, `eclassTerminals`, `extractPattern`, `distributionOfTokens`, `patternMap`, `distribution`, `modularity`, `countPattern`, `importFromCSV`.
- **Double guard**: Python `_isDBQuery` + Haskell `isDBCommand` provide defense-in-depth for the binary round-trip skip.

### New DB-Native Commands

- **`DBTopPattern`**: Memory-bounded pattern matching using rank-first-then-match. Queries top-M candidates by fitness, extracts trees via `extractBestFromDB`, checks pattern match via pure `patternMatches`/`patternMatchesAny`. Supports `isRoot` (root-only vs anywhere) and `negate` flags.
- **`DBReport`**: Extract expression, fitness, and optional profile-likelihood CI from DB pages. No in-memory graph needed.
- **`DBOptimize`**: Extract expression, re-fit with NLopt, write fitness back to fit DB. Accepts loss parameter.
- **`DBSubtrees`**: Walk `_best` tree via `expandTreeFromDB`, collect all reachable eclass IDs.
- **`DBGetNExprs`**: Extract N expression variants from a single e-class by reading its page.
- **`DBGetNEclasses`**: Collect e-class ID sets per e-node variant.
- **`DBEClassTerminals`**: Walk all e-nodes in a class, collect unique terminals with cycle detection.
- **`DBDistribution`**: Pattern enumeration over top-N expressions (bounded N ≤ 10000).
- **`DBModularity`**: Find reusable sub-components across top-N expressions.
- **`DBCountPat`**: Structural pattern counting in top-N expressions.
- **`DBPatternMap`**: Show wildcard bindings for pattern matches in top-N expressions.
- **`DBExtractPat`**: Enumerate patterns in a single expression.
- **`DBDistTokens`**: Token frequency counting in top-N expressions.

### Pure Helper Functions

- `getAllPatternsOnTree :: Fix SRTree -> Map Pattern Int` — pattern enumeration on reconstructed trees.
- `getAllTokensOnTree :: Fix SRTree -> Map Pattern Int` — token frequency counting.
- `patternMatches` / `patternMatchesAny` — structural pattern matching with `isRoot` support.

### Schema & Infrastructure

- **`enode_parent` reverse index table**: Populated during import and eqsat write-through for all node types (EUni, EBin, ENAry). Enables SQL-native parent/ancestor walks.
- **`parentsOf` / `ancestorsOf`** query functions in `Query.hs` (recursive CTE for ancestor walks).
- **`topNIn`** query function for ranking a filtered set of eclass IDs.
- **`expandTreeFromDB`** in `Extract.hs` — walk `_best` tree through DB pages, collect all reachable eclass IDs.
- **`backfill-parents` CLI command** in `srtree-db` — populate `enode_parent` for pre-existing databases.

### Bug Fixes

- Fixed `isRoot` semantics inversion in `dbTopPatternCmd` (Py.hs).
- Fixed `negate` parameter being silently ignored in `DBTopPattern`.
- Fixed `DBOptimize` hardcoding `NLL Gaussian` — now accepts loss parameter.
- Fixed `pareto(byFitness=False)` ignoring `byFitness` in DB mode — added `byFitness` to `DBPareto` constructor.
- Fixed `save(fname)` and `load(fname)` to redirect to `persist()`/`loadDB()` in DB mode.
- Fixed `hlpMap` misalignment (36 entries for 41 commands) — rebuilt with all entries.
- Fixed multi-word pattern truncation in `dbTopPatternCmd` (`v0 * x0` → `v0`).
- Fixed `patChildrenOf` for `patternMatchesAny` — recursive sub-expression matching.
- Added `Data.Ord (Down(..))` import for sorting in bounded-N commands.
- Fixed CSV header in `DBPareto` to toggle between "Size" and "DL" based on `byFitness`.

### Cleanup

- Removed redundant `db*()` Python methods: `dbTop`, `dbPareto`, `dbDistribution`, `dbCount`, `dbEqSat`. Main methods now route to DB commands automatically.
- Removed dead constructors `Clean` and `GetEClassIds` from `Command` data type.
- Removed `expandTreeFromDB` from `Extract.hs` export list (duplicate with `Commands.hs` version).
- Marked unused `fitPath` parameters with `_` prefix in `DBSubtrees`, `DBGetNExprs`, `DBGetNEclasses`, `DBEClassTerminals`.

### Documentation

- **Tutorial 17**: DB-only session tutorial demonstrating all features.
- **AGENTS.md**: Updated committed state, marked 6 larger features as done.

## 2.2.1

- Pattern wildcard mapping + e-class terminals
- eggp performance overhaul (3x speedup with -N4)
- Profile-likelihood CI overhaul
- Split-DB architecture
- NaN propagation
- DB bloat fixes

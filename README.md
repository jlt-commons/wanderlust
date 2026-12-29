# Wanderlust

Wanderlust is a discrete optimization library for Jolt: a pure, immutable core for
local search metaheuristics and subset selection, plus a declarative API built
around problem maps, neighborhoods, stop criteria, callbacks, and async
handles.

## Project layout

- `src/wanderlust/evaluation.clj`, `validation.clj`, `constraint.clj`,
  `objective.clj`, `problem.clj`, `numeric.clj` — problem model, evaluations,
  validations, exact-friendly numeric helpers.
- `src/wanderlust/protocols.clj`, `move.clj` — move, neighborhood, and value
  protocols.
- `src/wanderlust/numeric_vector.clj` — native array kernels for dense numeric
  vector range moves, with persistent-vector fallbacks for all other values.
- `src/wanderlust/search/` — search lifecycle (`core.clj`), move cache (`cache.clj`),
  baselines, descent, tabu, VNS, piped and parallel strategies.
- `src/wanderlust/subset/` — subset solutions, moves, size-bounded neighborhoods,
  subset problems, LR subset search, exhaustive subset iterator, and ID-based
  subset tabu memory.
- `src/wanderlust/util.clj` — limited queue, roulette selector, set utilities, and
  subset/solution iterators.
- `src/wanderlust/api.clj`, `api/`, `neighborhood.clj`, `random.clj` — declarative
  API facade, temperature calibration, tabu memory adapters, thread-safe random
  utilities.
- `test/wanderlust/` — domain tests and API tests.

## Quick start

```clojure
(require '[wanderlust.api :as w]
         '[wanderlust.neighborhood :as n]
         '[wanderlust.random :as rng])

(def durations [23 17 41 12 35 28 19 44 9 31 27 15 38 22 14])

(defn imbalance [assignment]
  (let [totals (reduce-kv (fn [acc idx team]
                            (update acc team + (durations idx)))
                          [0 0 0]
                          assignment)]
    (- (apply max totals) (apply min totals))))

(def partition-problem
  {:goal  :minimize
   :init  (fn [] (mapv (fn [_] (rng/uniform 0 3)) durations))
   :score imbalance})

(w/optimize partition-problem
            {:strategy     :parallel-tempering
             :replicas     4
             :neighborhood (n/combine [(n/single-assign [0 1 2]) n/pair-swap])
             :stop         {:max-runtime [2 :seconds]
                            :target-score 0}})
;; => {:status :done, :solution [...], :score 0, :runtime-ms ...,
;;     :time-since-improvement-ms ..., :steps ..., :accepted-moves ...,
;;     :rejected-moves ..., :history [...], :calibrated-temps {...}}
```

### Problem maps

| key | meaning |
| --- | --- |
| `:goal` | `:minimize` or `:maximize` (required) |
| `:init` | 0-arity fn creating a solution, or a fixed starting solution (required) |
| `:score` | 1-arity fn returning a number or `{:value number, ...}` (required) |
| `:score-delta` | optional `(fn [move sol cur-eval] new-eval-or-nil)` incremental evaluator |
| `:hard-constraints` | seq of `{:name :check f, :check-delta (fn [move sol cur-passed?] bool)}` |
| `:soft-constraints` | seq of `{:name :penalty f, :penalty-delta (fn [move sol cur-penalty] p)}` |

Scores and penalties are handled with promoting/exact-friendly arithmetic:
mixed `BigDecimal`/ratio values rationalize cleanly, non-finite scores or
penalties are rejected, combined overflow is rejected, and the exact numeric
type of zero/tiny penalties is preserved. `:score` may return a map carrying
auxiliary state (`{:value 27 :nearest {...}}`); the full map is passed back as
`cur-eval` to `:score-delta` and returned as `:evaluation` in the result.

Hard constraints reject invalid neighbors; the best `:solution` is always
valid (or `nil` if no valid solution was found). Soft constraint penalties are
added to `:score` when minimizing and subtracted when maximizing, and reported
under `:penalties` keyed by constraint name (default names are `:soft-0`,
`:soft-1`, ...; duplicate names are rejected).

### Options

`:strategy` defaults to `:random-descent`.

- `:random-descent` — random move per step, accepted if improving.
- `:steepest-descent` — best improving move from the whole neighborhood;
  naturally terminates (no `:stop` required).
- `:metropolis` — fixed-temperature acceptance; `:temp` auto-calibrated when
  omitted.
- `:simulated-annealing` — geometric cooling from `:max-temp` to `:min-temp`;
  optional `:cooling` in `(0, 1)`; temperatures auto-calibrated when omitted,
  with log-space interpolation and explicit cooling validation.
- `:parallel-tempering` — replicas at temperatures between `:min-temp` and
  `:max-temp` (strictly increasing), `:replicas` (default 8), `:replica-steps`
  (default 500); auto-calibrated when bounds are omitted.
- `:tabu` — best (or `:first-improvement? true`: first-best-admissible)
  admissible move with aspiration. `:tabu-size` is a positive integer or
  `[min max]` randomized tenure. `:tabu` supports:
  1. omitted — full-solution memory;
  2. 1-arity fn `(fn [move] attrs)` — move-only attributes, no `apply-move`
     needed while checking;
  3. 2-arity fn `(fn [move sol] attrs)` — previous solution on record, next
     solution on check;
  4. `{:record f :check g}` — directed attribute extraction without applying
     moves during checking;
  5. `{:init v-or-fn :tabu? f :register f}` — custom functional state machine.
  Ambiguous variadic/composed functions (e.g. `comp`) are rejected with a
  clear error; wrap them explicitly in `fn`.
- `:vnd` — variable neighborhood descent over `:neighborhoods`; naturally
  terminates.
- `:vns` — shaking over `:shaking`, then `:local-search` (defaults to
  steepest-descent with inherited `:neighborhood`); temperature-based nested
  local searches are pre-calibrated once.
- `:piped` — sequential `:stages`; each stage inherits `:neighborhood` when it
  omits one and runs with its own stop criteria; nested `:piped` stages are
  flattened unless they supply unsupported group-level stop/callbacks.
- `:random-search` — repeated random sampling via `:init`.
- `:exhaustive` — evaluates every element in `:solutions-seq`.

Blocking `optimize` requires `:stop` for non-terminating strategies. Nested
piped/VNS local searches also require their own stop unless an outer
`:max-runtime` can interrupt them. Unknown strategies, invalid stop values,
fractional step limits, reversed temperature bounds, and invalid cooling are
rejected before execution.

### Stop criteria

`:stop` accepts any combination of:

```clojure
{:max-runtime                  [2 :seconds]   ; bare number defaults to seconds
 :max-time-without-improvement [500 :ms]
 :max-steps                   100000
 :max-steps-without-improvement 5000
 :min-delta                   1e-6
 :target-score                0}
```

Units accept singular/plural forms and short aliases: `:ns`,
`:microsecond(s)`/`:us`, `:millisecond(s)`/`:ms`, `:second(s)`/`:s`,
`:minute(s)`/`:m`, `:hour(s)`/`:h`, `:day(s)`/`:d`.

### Results, callbacks, and async

Results carry `:status` (`:done`, `:stopped`, `:running`, or `:error`),
`:solution`, `:score`, `:evaluation`, `:penalties` (when soft constraints are
defined), `:runtime-ms`, `:time-since-improvement-ms`, `:steps`,
`:accepted-moves`, `:rejected-moves` (neighborhood strategies), `:history`
(unless `:history? false`), and `:calibrated-temps` when calibration occurred.
Each history entry has `:solution`, `:score`, `:runtime-ms`, `:delta-ms`,
`:step`, and `:timestamp`, plus `:penalties` when applicable.

Callbacks: `:progress?`, `:on-start`, `:on-best`, `:on-step`, `:on-stop`.
Callback/watch exceptions are captured and stop the search cleanly; sync
`optimize` rethrows them, async runs finish with `:status :error` and `:error`.

`w/optimize-async` returns a non-blocking handle implementing `IDeref`
(`@run` gives a live snapshot with merged live stats), `IRef` watches
(`add-watch`/`remove-watch`; `set-validator!` throws
`UnsupportedOperationException`), and `Closeable` (`with-open`).
`w/stop!` cooperatively stops and waits for final state; called from inside a
search callback, watch, or evaluation it signals stop non-blockingly instead
of deadlocking. `w/await` blocks with optional `timeout-ms`/`timeout-val`.
Omitting `:stop` is allowed for async searches.

`w/compare-strategies` benchmarks multiple strategies/neighborhoods over
`:runs` repetitions with shared defaults, returning best/mean scores, best
solution, and run results per label (overflow-safe mean and exact mixed-type
comparison).

### Built-in neighborhoods

All moves support `n/apply-move` and `n/move-type`; built-in moves are typed
records.

- Vector/permutation: `n/swap` (`#Swap`), `n/two-opt` (`#TwoOpt`),
  `n/two-opt-circular` (`#TwoOptCircular`), `n/insert` (`#Insert`).
- Subset (`#{...}` solutions): `(n/subset-swap domain)`
  (`#SubsetSwap`), `(n/subset-perturbation domain {:min-size .. :max-size ..})`
  (`#SubsetAdd`, `#SubsetRemove`, `#SubsetSwap`).
- Assignment (map or vector solutions): `(n/single-assign domain-or-fn)`
  (`#Assign`) where domain is a collection, `{k vals}` map, or `(fn [k] vals)`;
  `n/pair-swap` (`#PairSwap`).
- Combinators: `(n/combine coll-or-weighted-map)` (equal or custom weights,
  proportional resampling when a child has no moves),
  `(n/combine-uniform coll)` (exact uniform across all individual moves using
  `:num-moves`/`:all-moves` counts). Both work with built-ins, custom
  move-based maps (`:random-move`/`:all-moves`/`:apply-move`), and quick
  neighbor maps (`:random-neighbor`/`:all-neighbors`).

### Thread-safe random utilities

`wanderlust.random` provides thread-local random helpers: `uniform`, `rand-double`,
`rand-bool`, `rand-nth`, `shuffle`, `sample`, `weighted` (overflow-safe
rescaling, zero weights excluded), and `geometric`.

### Core library

The pure core is directly usable without the map-based facade:

```clojure
(require '[wanderlust.problem :as pr]
         '[wanderlust.objective :as obj]
         '[wanderlust.evaluation :as ev]
         '[wanderlust.constraint :as c]
         '[wanderlust.subset.problem :as sp]
         '[wanderlust.subset.neighborhood :as sn]
         '[wanderlust.subset.solution :as ss]
         '[wanderlust.search.core :as sc]
         '[wanderlust.search.algo.descent :as descent])

(def problem
  (sp/subset-problem {:ids (set (range 20))}
                     (obj/objective false
                                    (fn [sol _]
                                      (ev/simple-evaluation
                                       (reduce + 0 (ss/selected-ids sol)))))
                     5))

(def search (descent/steepest-descent problem (sn/single-swap-neighbourhood)))
(sc/start! search)
(ss/selected-ids (sc/best-solution search))
```

Core searches expose lifecycle (`start!`, `stop!`, `dispose!`), status,
best/current solutions, per-run runtime/steps/no-improvement/min-delta metrics,
listeners as callback maps, stop criterion records/functions, move caching,
and all strategy families (`wanderlust.search.algo.*`, `wanderlust.subset.search`).

## Performance

The range moves on vector solutions (`TwoOpt`, `TwoOptCircular`, and `Insert`)
use `jolt.native` regions over `long-array`/`double-array` storage when the
vector is uniformly `Double` values or `Long` values within the borrowed-array
fixnum range (`-2^60` through `2^60-1`) and the affected range is a sufficient
share of the vector. Smaller ranges and other values use the persistent-vector
implementation, preserving element types and semantics.
Native regions run as JIT-compiled code under `jolt run` and the REPL, and are
compiled to C by `jolt build` (which needs a C compiler). Jolt 0.8.31 or newer
is required; platforms without a native path fall back automatically.

## Test

```sh
jolt test
```

The test runner discovers every `*_test.clj` namespace under `test/`, runs
them with `clojure.test`, and exits non-zero on any failure or error.

## Code quality

CI runs the tests and checks code quality with
[jolt-metrics](https://github.com/jlt-commons/jolt-metrics) against the
committed queue baseline in `metrics-baseline.edn`. The quality gate fails on
new or worse queue findings, lint findings, near-duplicates, unused code, or
unreadable files.

```sh
jolt metrics                 # Markdown report over the repo
jolt metrics report.html     # self-contained HTML report
jolt metrics:baseline        # regenerate metrics-baseline.edn
```

The report configuration lives in `.jolt-metrics.edn`; public functions in the
`wanderlust.*` namespaces are treated as the library API by cleanup checks.

## License

Apache License 2.0. See `LICENSE`.

https://github.com/Engelberg/mister-rogers

## Attribution

Clojure API inspired by [mister-rogers](https://github.com/Engelberg/mister-rogers)
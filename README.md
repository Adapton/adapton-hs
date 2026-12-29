# adapton-hs

[Run the type checker and explore the experiment drivers](EXAMPLES.md)

Adapton in Haskell. Named cells hold inputs, thunks cache results, and
forcing a thunk repairs the dependencies that changed since it last ran.

```haskell
import Adapton

example :: ((Int,Int),String)
example = run History $ do
  x <- cell "input" (20 :: Int)
  twice <- thunk "double" x $ \c -> (*2) <$> get c
  a <- force twice
  put x 21
  b <- force twice
  pure (a,b)
```

The result is `((40,42),historyJSON)`. Use `run Performance` to skip logging.
Each run starts with a fresh graph. Keep the initial computation, edits and
subsequent demands in the same run.

## Install from source

Version 0.2.0.0 supports [Adapton standard v9](https://github.com/Adapton/adapton-consensus/blob/v9/standard/release-v9.md), including Standing Demand.

In a Cabal project, add `adapton-hs` to your component's
`build-depends` and include this stanza in `cabal.project`.

```cabal
source-repository-package
  type: git
  location: https://github.com/Adapton/adapton-hs.git
  tag: v0.2.0.0
```

## Crossover plots

For 32,768 values and 16 edits, the DCG ran 2.49× as fast as repeated sorting for **full output**
(211.35 vs 526.91 ms). Requesting just the first 256 took 5.68 ms.

Each point includes the initial demand and all subsequent edits and demands.
The dashed orange line sorts the whole input from scratch each time.
Solid blue lines use the demanded computation graph (DCG). Lines connect
measured medians. The vertical scale varies by panel.

| 4,096 values | 8,192 values |
|---|---|
| ![4,096 values](bench/4096.svg) | ![8,192 values](bench/8192.svg) |
| **16,384 values** | **32,768 values** |
| ![16,384 values](bench/16384.svg) | ![32,768 values](bench/32768.svg) |

The first three result columns give the earliest **measured edit count**
at which the median DCG time beats a full sort and stays ahead at every
later sample. Zero includes the initial build. A dash means no sustained
crossover through edit 16. The last four columns are total milliseconds at edit 16.

| Values | First 256 | First 10% | All | Sort ms | 256 ms | 10% ms | All ms |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 4,096 | 0 | 0 | 1 | 24.84 | 0.98 | 1.61 | 13.78 |
| 8,192 | 0 | 0 | 2 | 61.30 | 1.75 | 3.31 | 33.63 |
| 16,384 | 0 | 0 | 4 | 187.68 | 2.74 | 8.60 | 95.83 |
| 32,768 | 0 | 0 | 2 | 526.91 | 5.68 | 18.73 | 211.35 |

This [benchmark](bench/) uses a balanced merge tree with 256-value leaves.
It follows the [Rust crossover plots](https://github.com/Adapton/adapton-rs#crossover-plots)
in presentation. The fixed blocks and point replacements differ from report 94
and the shared consensus experiments. Prefix comparisons combine reduced demand
and reuse. Only the full-output comparison asks both strategies for the same result.

<details>
<summary>Method, raw timings and reproduction</summary>

Each leaf sorts its block. Each internal thunk merges up to the requested
prefix length. Each edit replaces one block with a copy whose first value is
a new minimum. This changes every requested prefix. The baseline uses
Data.List.sort. Both start with prepared blocks and edits.
Timing includes applying edits and retaining each output, excludes input
generation and verification, and uses history off. Every prefix was checked
element for element against the corresponding fresh sort after timing.

For each size, [the runner](bench/run.py) discards one warm-up round and measures
five seeds (11–15), rotating strategy order and shuffling checkpoints.
Each checkpoint starts a fresh graph. Input values follow the Park–Miller
recurrence (multiplier 48271). Edit i, starting at zero, writes −i−1 to
block (11 + 37i) modulo the block count. The 10% demand rounds down.
[Raw nanoseconds](bench/samples.csv) include runtime and GC noise.
The timer fully evaluates each demanded list. A major GC precedes each timed strategy.

A separate [history probe](bench/history.csv) used 4,096 values, four edits
and seeds 11–15, running each seed in a fresh process per mode with rotation 0.
Median full-output time rose from 5.47 ms to 712.81 ms with the optional
`history` argument. This includes generating and traversing the JSON string
but excludes disk I/O. These samples are separate from the plots.

Measured on a shared Linux Xeon Platinum 8573C host with GHC 9.6.6.
Use these results for comparisons within this port. Near ties can change
across runs. From the repository root, with Python 3.12 available, run

```sh
ghc -O2 -isrc -outputdir /tmp/hsperf bench/Main.hs -o /tmp/hstime
python3 bench/run.py /tmp/hstime
python3 bench/plot.py
```

The plot script regenerates the SVGs and prints the replacement table rows.
</details>

## Build and check

CI uses [`consensus-ref`](consensus-ref) to select the [adapton-consensus](https://github.com/Adapton/adapton-consensus) checkout.
Run the shared experiments with that checkout to reproduce the check. The checker compares
outputs with fresh computations and normalized DCG histories with the standard.
Timing and crossover points are measured separately.

This port is a **Secondary** member. Once the Core implementations agree on a change,
Secondary ports can advance independently by updating their reference and rerunning the checks.
See the [adoption process](https://github.com/Adapton/adapton-consensus/blob/main/WORKFLOW.md) and [member status](https://github.com/Adapton/adapton-consensus/blob/main/members.json).

Tested on Linux with GHC 9.6.6, Cabal 3.10.3.0 and Python 3.
The Haskell dependencies ship with that GHC distribution.
From this directory, with the standard in a sibling checkout, run

```sh
git clone https://github.com/Adapton/adapton-consensus.git ../consensus
git -C ../consensus checkout "$(cat consensus-ref)"
cabal build all --offline
cabal test --offline
python3 test/check.py "$(cabal list-bin exe:consensus-hs)" ../consensus
```

Append experiment names to run a subset.

The Python adapter reads experiment inputs, runs the Haskell executable and
passes its raw history and output to upstream `tools/compare.py`. It selects
`haskell` as the implementation name in memory. It leaves the comparison,
from-scratch oracles, standard files and upstream checkout unchanged.
The executable receives no reference outputs or histories.

Passing the suite does not establish equivalence for arbitrary programs.

## Design and limitations

* `src/Adapton.hs` uses a strict State monad and a heterogeneous graph.
  Typeable checks the type of each boxed value on extraction. Cell and
  thunk handles are typed names. Use a consistent type for each name.
  Name spaces use rendered strings, so reserve parentheses for `call`.
* A thunk key must identify its code and every captured input that can
  change under that name. Haskell functions have no general equality.
  If the code changes, include a different tag in the key. Reuse of an
  equal key retains the earlier body. Cycles and inconsistent uses can
  raise errors. Use `get` or `getAt` inside a thunk. `peek` bypasses tracking.
* A projected read stores a pure projection and the value it saw. Make
  projections total across future cell values. On repair, force edges
  recheck the original observation before deciding to re-evaluate.
  Haskell evaluation of a pure value never creates a graph demand.
* The engine uses one computation monad for both observers and
  thunk bodies. It does not statically enforce the inner/outer distinction.
  Performance mode suppresses history and observer edges. There is no
  graph garbage collector or projected force.
* The experiment modules in `app/` implement the shared experiments. In
  particular the type checker implements the small expression fragment
  used by the standard. The drivers are not general-purpose collections.

## Provenance

The engine and experiment algorithms are Haskell adaptations of
[adapton-ml](https://github.com/Adapton/adapton-ml/tree/main)
and the [OCaml consensus drivers](https://github.com/Adapton/adapton-ml/tree/main/experiments).
This port uses an isolated functional graph, typed projections and explicit
memo keys. Distributed under the Apache License 2.0. See LICENSE.


## Standing Demand (v9)

Use `group`, `observe`, `value`, `stabilize` and `release` inside a graph session. Capture `checkpoint` immediately after demanding the root. Observe forces a root before registering it. Stabilization forces live registrations in order, including duplicates. Release affects just one registration. Discard a failed session. Keep published values immutable for settled comparisons.

Run `python3 test/standing.py ../consensus` after the normal build with the consensus checkout at v9. The driver checks the six v8 count windows and both v9 observer scripts against ordinary demands.

For timing without counters, use `Timing` with history disabled. Run `python3 test/v8.py ../consensus` for the settled fixtures and `python3 test/mixed.py ../consensus` for ordered failures and the shared Problems panel. The mixed checker uses a flat context with one input cell per definition. It checks both programs against fresh answers, and compares histories and counts with ordinary demand on the same graph.

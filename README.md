# adapton-hs

This initial implementation targets standard v3. CI pins the last v3
commit because the upstream default branch now requires two new sorts.
For the checks below, use the pinned tree after cloning the standard
with `git -C ../consensus checkout "$(cat consensus-ref)"`.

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

## Build and check

Tested on Linux with GHC 9.6.6, Cabal 3.10.3.0 and Python 3.
The Haskell dependencies ship with that GHC distribution.
From this directory, with the standard in a sibling checkout, run

```sh
git clone https://github.com/Adapton/adapton-consensus.git ../consensus
cabal build all --offline
cabal test --offline
python3 test/check.py "$(cabal list-bin exe:consensus-hs)" ../consensus
```

Append experiment names to run a subset. The workflow tracks the ref in
`consensus-ref` (normally `main`). To reproduce the initial results use
`git -C ../consensus checkout c405797dc6774463b06d627e6d7510222609516a`.

The Python adapter reads experiment inputs, runs the Haskell executable and
passes its raw history and output to upstream `tools/compare.py`. It selects
`haskell` as the implementation name in memory. It leaves the comparison,
from-scratch oracles, standard files and upstream checkout unchanged.
The executable receives no reference outputs or histories.

| Standard v3 experiment | Outputs | Events | Node records | Edge records |
|---|---:|---:|---:|---:|
| mergesort | 21 | 21,536 | 2,772 | 10,957 |
| typecheck | 8 | 2,439 | 290 | 1,582 |
| listtree-list | 25 | 21,008 | 3,406 | 9,372 |
| listtree-tree | 25 | 18,810 | 3,307 | 8,733 |

These counts describe normalized histories, including operation counts in
timed spans. The checker ignores value and body printing and edge status.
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
* This first version uses one computation monad for both observers and
  thunk bodies. It does not statically enforce the inner/outer distinction.
  Performance mode suppresses history and observer edges. There is no
  graph garbage collector, wall-clock benchmark harness or projected force.
* The experiment modules in `app/` cover the version 3 workloads. In
  particular the type checker implements the small expression fragment
  used by the standard. The drivers are not general-purpose collections.

## Provenance

The engine and experiment algorithms are Haskell adaptations of
[adapton-ml](https://github.com/Adapton/adapton-ml/tree/57a1eaca0d02813c0841bc6406d436e5b9612dd5)
and the [OCaml consensus drivers](https://github.com/Adapton/adapton-consensus/tree/c405797dc6774463b06d627e6d7510222609516a/drivers/ocaml).
This port uses an isolated functional graph, typed projections and explicit
memo keys. Distributed under the Apache License 2.0. See LICENSE.

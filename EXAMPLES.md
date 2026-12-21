# Follow a type error through three edits

Run this small example from the repository root. It uses the same checker as the standard’s `typecheck` experiment with the first three edits. Eight pairs give sixteen definitions. Each `b` uses its corresponding `a` and the preceding `b`, starting with zero.

```sh
cabal run exe:consensus-hs -- typecheck 8 0 0 0 '[(0,"same"),(0,"new"),(0,"orig")]' history.json
```

Read the first two entries of each answer. The checker encodes each definition as `100 × type code + error count`. Int has code 0 and Float has code 1.

| Demand | Definition of `a0` | `a0`, `b0` | What changed |
|---|---|---|---|
| Initial | `0` | `0, 0` | Both are integers. |
| Same type | `0 + 1000` | `0, 0` | The expression changed, but its type stayed Int. |
| New type | `1.5` | `100, 1` | Integer addition flags the Float operand. Its result is still Int. |
| Restore | `0` | `0, 0` | The error disappears. |

The driver writes the graph history to `history.json`.

## Read the implementation

Follow the `Branch` and `Bucket` cases through `getAt`. Then see how `typeExperiment` groups definition steps into a tree.

- [Type checker and hash trie](app/Typecheck.hs)
- [Driver](app/Main.hs)
- [List trees and merge sort](app/ListTree.hs)
- [Chunking and trie grid](app/Chunking.hs)
- [Agreement runner](test/check.py)
- [Merge sort](app/Trees.hs)

The [shared manifest](https://github.com/Adapton/adapton-consensus/blob/6100b0d81a0299af1ea570226327404397ffd49e/experiments.json) also covers two rename workloads and scope changes. The [trie grid](https://github.com/Adapton/adapton-consensus/blob/6100b0d81a0299af1ea570226327404397ffd49e/standard/general-chunking.md) varies the chunk boundaries and the branching layout. [Watch type checking after an edit](https://adapton.github.io/adapton-reports/026/#movie).

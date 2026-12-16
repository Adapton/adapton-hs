"""Run the upstream checker without modifying its checkout or the standard."""
import json, pathlib, subprocess, sys, tempfile

exe, repo, *names = sys.argv[1:]
root = pathlib.Path(repo).resolve()
sys.path.insert(0, str(root / "tools"))
import compare

compare.IMPLS = ("haskell",)
failed = False
seen = set()
experiments = json.loads((root / "experiments.json").read_text())
if (root / "standard" / "VERSION").read_text().strip() == "4":
    required = {
        "typecheck": ("typecheck", None),
        "listtree-list": ("listtree", "list"),
        "listtree-tree": ("listtree", "tree"),
        "mergesort-list": ("listtree", "sort-list"),
        "mergesort-tree": ("listtree", "sort-tree"),
    }
    actual = {e["name"]: (e["kind"], e.get("mode")) for e in experiments}
    if len(actual) != len(experiments) or not required.items() <= actual.items():
        sys.exit("Incomplete, duplicate or misconfigured v4 experiments")

for ex in experiments:
    name = ex["name"]
    if names and name not in names:
        continue
    seen.add(name)
    edits = ex.get("removals", ex.get("edits"))
    if "edits" in ex:
        edits = [(i, str(v)) for i, v in edits]
    arg = repr(edits).replace("'", '"')
    with tempfile.TemporaryDirectory() as tmp:
        d = pathlib.Path(tmp)
        with (d / "haskell.out").open("w") as out:
            subprocess.run([exe, name, str(ex["n"]), str(ex["k"]), str(ex.get("seed",0)),
                            str(ex.get("sticky_above",0)), arg, str(d / "haskell.json")],
                           stdout=out, check=True)
        ok, report, summary = compare.against_standard(ex, tmp, str(root / "standard"))
        print(report, flush=True)
        failed |= not ok or summary.get("haskell") != "agrees"
sys.exit(failed or not seen or bool(set(names)-seen))

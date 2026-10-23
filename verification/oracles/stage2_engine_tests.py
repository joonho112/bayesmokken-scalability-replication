#!/usr/bin/env python3
"""verification/oracles/stage2_engine_tests.py -- run the paired comparison's
deterministic engine tests from this archive's copy.

    python3 -I verification/oracles/stage2_engine_tests.py

The paired comparison's engine (paired-comparison/engine/) ships with the
deterministic tests it was verified with before the cloud run: fixed response
matrices, arithmetic draw vectors, fake workers and exact-arithmetic fixtures.
None of them draws a random number; the stochastic generators refuse to run
anywhere but on a verified Google Cloud node, and the tests check that refusal
too.

The tests were written for the research tree's layout
(codebase/research/v4/revision-study/{R,tests,protocol,run}, and the v2/v3
constructors beside it). This script rebuilds that layout in a temporary
directory from paired-comparison/SOURCES.csv -- every deposited engine and
protocol file back at the source path it was copied from -- runs each test the
way its header says, and compares the validation receipt each test rewrites
with the receipt deposited beside it. Nothing in the archive is written to
except the two result files next to this script.

Each test is classified as
  passed              exit 0, and its rewritten receipt carries the deposited
                      receipt's checks, all true;
  refused-off-cloud   it stopped at the cloud-node guard ("verified GCP");
  failed              anything else.
"""
import csv
import json
import pathlib
import shutil
import subprocess
import sys
import tempfile

HERE = pathlib.Path(__file__).resolve().parent
ROOT = HERE.parent.parent
PC = ROOT / "paired-comparison"
PREFIX = "paper-A-bayesian-scalability/"
STUDY = "codebase/research/v4/revision-study"
GUARD = "verified GCP"

# name, command (run from cwd, relative to the rebuilt tree), cwd, receipt the test rewrites
TESTS = [
    ("test-comparators.R", ["Rscript", "tests/test-comparators.R"], STUDY,
     "tests/comparator-integration.json"),
    ("test-runner.R", ["Rscript", f"{STUDY}/tests/test-runner.R"], ".",
     "tests/runner-validation.json"),
    ("test-runner-extension.R", ["Rscript", f"{STUDY}/tests/test-runner-extension.R"], ".",
     "tests/runner-extension-validation.json"),
    ("test-sample-factory.R", ["Rscript", f"{STUDY}/tests/test-sample-factory.R"], ".",
     "tests/sample-factory-validation.json"),
    ("theory-fixtures.py", [sys.executable, "-I", f"{STUDY}/tests/theory-fixtures.py"], ".", None),
]


def rebuild(tree):
    with (PC / "SOURCES.csv").open(newline="", encoding="utf-8") as fh:
        rows = list(csv.DictReader(fh))
    n = 0
    for r in rows:
        src = r["source_path"]
        if not src.startswith(PREFIX + "codebase/"):
            continue
        dst = tree / src[len(PREFIX):]
        dst.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(PC / r["deposit_path"], dst)
        n += 1
    return n


def passed(value):
    # A check is recorded either as a bare boolean or as {"passed": ..., "detail": ...}.
    return value is True or (isinstance(value, dict) and value.get("passed") is True)


def compare(deposited, rewritten):
    a = json.loads(deposited.read_text(encoding="utf-8"))
    b = json.loads(rewritten.read_text(encoding="utf-8"))
    ca, cb = a.get("checks") or {}, b.get("checks") or {}
    missing = sorted(set(ca) - set(cb))
    extra = sorted(set(cb) - set(ca))
    false = sorted(k for k, v in cb.items() if not passed(v))
    changed = sorted(k for k in set(ca) & set(cb) if ca[k] != cb[k])
    return {"deposited_checks": len(ca), "rerun_checks": len(cb),
            "status_deposited": a.get("status"), "status_rerun": b.get("status"),
            "missing": missing, "extra": extra, "not_true": false, "detail_differs": changed,
            "identical_checks": not missing and not extra and not false and not changed}


def main():
    results = []
    with tempfile.TemporaryDirectory(prefix="stage2-engine-") as tmp:
        tree = pathlib.Path(tmp)
        placed = rebuild(tree)
        for name, cmd, cwd, receipt in TESTS:
            p = subprocess.run(cmd, cwd=tree / cwd, capture_output=True, text=True)
            out = (p.stdout + p.stderr).replace(str(tree), "<tree>")
            last = [l for l in out.strip().splitlines() if l.strip()][-1:] or [""]
            row = {"test": name, "exit": p.returncode, "last_line": last[0][:200]}
            if p.returncode == 0:
                row["status"] = "passed"
                if receipt:
                    cmp = compare(PC / "engine" / receipt, tree / STUDY / receipt)
                    row["receipt"] = receipt.split("/")[-1]
                    row.update(cmp)
                    if not cmp["identical_checks"]:
                        row["status"] = "failed"
            elif GUARD in out:
                row["status"] = "refused-off-cloud"
                row["refusal"] = next(l for l in out.splitlines() if GUARD in l)[:200]
            else:
                row["status"] = "failed"
                row["tail"] = out.strip().splitlines()[-5:]
            results.append(row)
            print(f"{row['status']:<18} {name:<26} "
                  + (f"receipt {row['receipt']}: {row['rerun_checks']} / {row['deposited_checks']} checks identical"
                     if row.get("receipt") and row["status"] == "passed" else row["last_line"]))
    failed = [r for r in results if r["status"] == "failed"]
    receipt = {"schema": "stage2-engine-tests-1", "files_placed": placed,
               "layout": "paired-comparison/SOURCES.csv source paths, rebuilt in a temporary directory",
               "python": sys.version.split()[0], "results": results,
               "passed": sum(r["status"] == "passed" for r in results),
               "refused_off_cloud": sum(r["status"] == "refused-off-cloud" for r in results),
               "failed": len(failed)}
    (HERE / "stage2-engine-tests.json").write_text(json.dumps(receipt, indent=2) + "\n", encoding="utf-8")
    md = ["# Stage-2 engine tests, run from the archive copy", "",
          f"{placed} deposited engine and protocol files placed back at their recorded source paths "
          "(`paired-comparison/SOURCES.csv`) in a temporary directory; each test run as its header says.", "",
          "| Test | Result | Receipt it rewrites | Checks (rerun / deposited) |", "|---|---|---|---|"]
    for r in results:
        checks = f"{r['rerun_checks']} / {r['deposited_checks']}, identical" if r.get("identical_checks") else (
            f"{r.get('rerun_checks')} / {r.get('deposited_checks')}" if r.get("receipt") else "—")
        md.append(f"| `{r['test']}` | {r['status']} | {r.get('receipt', '— (prints its fixtures)')} | {checks} |")
    md += ["", f"{receipt['passed']} passed, {receipt['refused_off_cloud']} refused off-cloud, "
           f"{receipt['failed']} failed."]
    (HERE / "stage2-engine-tests.md").write_text("\n".join(md) + "\n", encoding="utf-8")
    print(f"{receipt['passed']} passed, {receipt['refused_off_cloud']} refused off-cloud, {receipt['failed']} failed")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())

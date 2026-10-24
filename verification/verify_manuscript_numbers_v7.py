#!/usr/bin/env python3
"""verification/verify_manuscript_numbers_v7.py -- does the REBUILT article ledger
agree with the article (manuscript v7)?

    Rscript exhibits/00_build_all.R                       # first
    python3 -I verification/verify_manuscript_numbers_v7.py

The article's own number audit is paired-comparison/tools/verify_numbers.py,
byte-identical to the manuscript's. It runs 122 checks in four categories:
regeneration (the ledger and tables rebuild byte-identically), data (predicates
over the ledger and the saved results), wording (each number grepped in the
LaTeX text where it is printed) and pdf (the PDFs are fresh and carry the
headline strings).

This script runs that audit's OWN code -- not a re-typed copy -- statement by
statement, against this archive:

  * the ledger every predicate reads is the one this archive rebuilt
    (outputs/key_numbers.csv), not the deposited copy;
  * the category-based policy runs only regeneration and data checks (28);
    the 94 other registered checks are outside that policy. One wording check
    could use the deposited floats/tab3_srs.tex, making 29 checks technically
    possible here; the remaining 93 need manuscript sources or PDFs. All 122
    run in the manuscript's `make check`.

The run is reconciled against verification/expected/v7-check-register.csv,
taken from a run of the same audit in the manuscript directory: every
regeneration and data check of the register must run here and pass, and no
other check may run. --register <manuscript dir> regenerates that register.
"""
import ast
import csv
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
AUDIT_NAME = Path("tools") / "verify_numbers.py"
REGISTER = ROOT / "verification" / "expected" / "v7-check-register.csv"
PORTABLE = {"regeneration", "data"}


class ManuscriptScope(Exception):
    """Raised for text statements outside the archive execution policy."""


class _NoText:
    def __getattr__(self, name): raise ManuscriptScope(name)
    def __contains__(self, item): raise ManuscriptScope("in")
    def __str__(self): raise ManuscriptScope("str")
    def __len__(self): raise ManuscriptScope("len")
    def __iter__(self): raise ManuscriptScope("iter")


class _NoTextDict(dict):
    def __getitem__(self, key): return _NoText()


def run_audit(audit_root, archive_mode, ledger=None):
    path = audit_root / AUDIT_NAME
    text = path.read_text()
    tree = ast.parse(text)
    pass3 = next(i for i, line in enumerate(text.splitlines(), 1)
                 if line.lstrip().startswith("#") and "PASS 3" in line)
    ns = {"__file__": str(path), "__name__": "__v7_audit__"}
    record, skipped = [], 0
    for stmt in tree.body:
        if archive_mode and stmt.lineno >= pass3:
            break                                   # PASS3 and the audit's own summary
        if archive_mode and isinstance(stmt, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "SRC" for t in stmt.targets):
            ns["SRC"] = _NoTextDict()
            continue
        if archive_mode and isinstance(stmt, ast.FunctionDef) and stmt.name == "needle":
            def needle(*args, **kwargs):
                raise ManuscriptScope("needle")
            ns["needle"] = needle
            continue
        # Text statements are outside this category-based execution policy,
        # including the feasible SRS-float wording check. Register reconciliation
        # below catches any selected data check this would drop.
        if archive_mode and any(isinstance(n, ast.Name) and n.id in ("SRC", "needle")
                                for n in ast.walk(stmt)):
            skipped += 1
            continue
        try:
            exec(compile(ast.Module([stmt], type_ignores=[]), str(path), "exec"), ns)
        except ManuscriptScope:
            skipped += 1
            continue
        except SystemExit:
            continue
        if isinstance(stmt, ast.FunctionDef) and stmt.name == "ok":
            inner = ns["ok"]
            def ok(label, cond, detail="", cat=None, _inner=inner):
                before = dict(ns["CAT"])
                _inner(label, cond, detail, cat)
                after = ns["CAT"]
                category = next(k for k in after if after[k] != before.get(k, 0))
                record.append((label, category, bool(cond)))
            ns["ok"] = ok
        if archive_mode and ledger is not None and isinstance(stmt, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "L5" for t in stmt.targets):
            with ledger.open() as fh:
                ns["L5"] = {r["key"]: r["value"] for r in csv.DictReader(fh)}
    return record, skipped


def main():
    args = sys.argv[1:]
    if "--register" in args:
        manuscript = Path(args[args.index("--register") + 1]).resolve()
        record, _ = run_audit(manuscript, archive_mode=False)
        REGISTER.parent.mkdir(parents=True, exist_ok=True)
        with REGISTER.open("w", newline="", encoding="utf-8") as fh:
            w = csv.writer(fh)
            w.writerow(["label", "category", "result_in_manuscript"])
            w.writerows([(l, c, "PASS" if r else "FAIL") for l, c, r in record])
        print(f"wrote {REGISTER.relative_to(ROOT)}: {len(record)} checks")
        return 0
    ledger = Path(args[args.index("--ledger") + 1]) if "--ledger" in args else ROOT / "outputs" / "key_numbers.csv"
    if not ledger.exists():
        print("FAIL  outputs/key_numbers.csv missing -- run exhibits/00_build_all.R first")
        return 1
    with REGISTER.open(encoding="utf-8") as fh:
        reg = list(csv.DictReader(fh))
    want = [r["label"] for r in reg if r["category"] in PORTABLE]
    print("\narticle number concordance (manuscript v7 audit, run against this archive)")
    print("-" * 72)
    record, skipped = run_audit(ROOT / "paired-comparison", archive_mode=True, ledger=ledger)
    got = [l for l, _, _ in record]
    failed = [l for l, _, r in record if not r]
    missing = [l for l in want if l not in got]
    extra = [l for l in got if l not in want]
    from collections import Counter
    by_cat = Counter(c for _, c, _ in record)
    reg_cat = Counter(r["category"] for r in reg)
    print("ran here:", ", ".join(f"{c} {by_cat[c]}" for c in sorted(by_cat)),
          f"| statements outside execution policy: {skipped}")
    print("register:", ", ".join(f"{c} {reg_cat[c]}" for c in ("regeneration", "data", "wording", "pdf")))
    for l in failed:
        print("FAIL ", l)
    for l in missing:
        print("MISS ", l)
    for l in extra:
        print("EXTRA", l)
    ok = not failed and not missing and not extra and len(got) == len(want)
    print(f"{len(got) - len(failed)} / {len(want)} policy-selected portable checks pass"
          + ("" if ok else "  -- NOT RECONCILED"))
    print("policy: 28 selected; 94 registered checks not run (29 technically possible here; 93 manuscript-only)")
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())

#!/usr/bin/env python3
"""Keep the guide's icon styles and font limited to the icons it uses."""
from pathlib import Path
import hashlib
import json
import os
import re
import shutil

ROOT = Path(__file__).resolve().parent.parent
DOCS = ROOT / "docs"
output = Path(os.environ.get("QUARTO_PROJECT_OUTPUT_DIR", "_book"))
if not output.is_absolute():
    output = DOCS / output

manifest = json.loads((DOCS / "assets" / "guide-icons.json").read_text())
font = DOCS / "assets" / "guide-icons.woff"
if hashlib.sha256(font.read_bytes()).hexdigest() != manifest["font_sha256"]:
    raise SystemExit("The guide icon font does not match its manifest.")

used = set()
for path in output.rglob("*"):
    if path.suffix in {".html", ".js"}:
        used.update(re.findall(r"\bbi-([a-z0-9-]+)", path.read_text(encoding="utf-8")))
missing = used - set(manifest["icons"])
if not used or missing:
    raise SystemExit(f"Rebuild the guide icon font for these icons: {sorted(missing)}")

css_path = output / "site_libs" / "bootstrap" / "bootstrap-icons.css"
css = css_path.read_text(encoding="utf-8")
rule = re.compile(r'\.bi-([\w-]+)::before\s*\{\s*content:\s*"\\([0-9a-f]+)";\s*\}\s*')
definitions = dict(rule.findall(css))
for name in used:
    if definitions.get(name) != manifest["icons"][name]:
        raise SystemExit(f"Guide icon mapping changed: {name}")

# Preserve the upstream copyright, licence notice, font face, and base styles.
css = rule.sub(lambda match: match.group(0) if match.group(1) in used else "", css)
css_path.write_text(css, encoding="utf-8")
shutil.copyfile(font, css_path.with_name("bootstrap-icons.woff"))
print(f"Guide icons: {len(used)} used styles and the matching font retained.")

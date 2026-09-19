from pathlib import Path
import re
import subprocess
import sys

root = Path(__file__).resolve().parents[1]
problems = []
for path in [root / "README.md", root / "CITATION.cff"]:
    text = path.read_text(encoding="utf-8")
    if "YOUR_GITHUB_USERNAME" in text:
        problems.append(f"Replace YOUR_GITHUB_USERNAME in {path.name}")

cff = (root / "CITATION.cff").read_text(encoding="utf-8")
if "orcid:" not in cff or "0000-0000-0000-0000" in cff:
    problems.append("Add your real ORCID URI to CITATION.cff")

# Check git-tracked data if run inside a git repository.
try:
    tracked = subprocess.check_output(["git", "ls-files"], cwd=root, text=True, stderr=subprocess.DEVNULL).splitlines()
    risky = [x for x in tracked if x.startswith("data/raw/") and not x.endswith(".gitkeep")]
    if risky:
        problems.append("Raw data files are tracked by git: " + ", ".join(risky[:10]))
except Exception:
    pass

if problems:
    print("Release check failed:")
    for p in problems:
        print(f" - {p}")
    sys.exit(1)
print("Release metadata checks passed.")

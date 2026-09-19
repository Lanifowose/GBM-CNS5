from __future__ import annotations
from datetime import datetime, timezone
from pathlib import Path
import hashlib, json, platform, subprocess, sys

root = Path(__file__).resolve().parents[1]

def sha256(path: Path):
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()

inputs = []
for base in [root / "data" / "raw", root / "data" / "processed"]:
    if base.exists():
        for p in base.rglob("*"):
            if p.is_file() and p.name != ".gitkeep":
                inputs.append({"path": str(p.relative_to(root)), "bytes": p.stat().st_size, "sha256": sha256(p)})

try:
    commit = subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=root, text=True).strip()
except Exception:
    commit = None

manifest = {
    "created_utc": datetime.now(timezone.utc).isoformat(),
    "python": sys.version,
    "platform": platform.platform(),
    "git_commit": commit,
    "inputs": inputs,
}
out = root / "results" / "analysis_manifest.json"
out.write_text(json.dumps(manifest, indent=2), encoding="utf-8")
print(out)

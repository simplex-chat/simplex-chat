import json
import os
import subprocess
import sys

root = sys.argv[1]
errors = []
sources = json.load(open(os.path.join(root, "tools", "sources.json")))
for name, source in sources.items():
    path = os.path.join(root, name)
    if not os.path.exists(os.path.join(path, ".git")):
        continue
    head = subprocess.run(["git", "-C", path, "rev-parse", "HEAD"], capture_output=True, text=True).stdout.strip()
    if head != source["rev"]:
        errors.append(f"{name} is at {head or 'no commit'}, sources.json pins {source['rev']}")
if errors:
    sys.exit("\n".join(errors))

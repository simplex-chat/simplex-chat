import json
import os
import re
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
project = os.path.join(root, "..", "..", "cabal.project")
if os.path.exists(project):
    pin = re.search(r"location: https://github\.com/simplex-chat/hs-jpeg-turbo\.git\s+tag: (\w+)", open(project).read())
    if not pin:
        errors.append("cabal.project has no tag of hs-jpeg-turbo")
    elif pin.group(1) != sources["hs-jpeg-turbo"]["rev"]:
        errors.append(f"cabal.project pins hs-jpeg-turbo at {pin.group(1)}, sources.json at {sources['hs-jpeg-turbo']['rev']}")
if errors:
    sys.exit("\n".join(errors))

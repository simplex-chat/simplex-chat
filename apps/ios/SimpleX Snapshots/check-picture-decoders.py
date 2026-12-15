#!/usr/bin/env python3

import re
import sys
from pathlib import Path

DECODE = re.compile(
    r"UIImage\((?:data|contentsOfFile|named):|\bCGImageSourceCreate\w*|CIImage\((?:data|contentsOf):|loadObject\(ofClass: UIImage"
    r"|UIPasteboard\.general\.images?\b(?!\s*=)|copyCGImage|as\? UIImage"
)

BUNDLED_PICTURES = [
    "Shared/Views/Call/CallController.swift: UIImage(named:",
    "Shared/Views/Chat/ComposeMessage/ContextItemView.swift: UIImage(named:",
    "Shared/Views/Helpers/NameBadge.swift: UIImage(named:",
    "SimpleXChat/Theme/ChatWallpaperTypes.swift: UIImage(named:",
]

PICKED_PICTURES_OF_OTHER_FORMATS = [
    "Shared/Views/Chat/ComposeMessage/ComposeView.swift: UIImage(contentsOfFile:",
    "Shared/Views/Helpers/ImagePicker.swift: UIImage(data:",
    "SimpleXChat/ImageUtils.swift: UIImage(contentsOfFile:",
    "SimpleXChat/ImageUtils.swift: CGImageSourceCreateWithURL",
    "SimpleXChat/ImageUtils.swift: CGImageSourceCreateThumbnailAtIndex",
]

SHARED_SCREENSHOTS = [
    "SimpleX SE/ShareModel.swift: as? UIImage",
]

CAMERA_PHOTOS = [
    "Shared/Views/Helpers/ImagePicker.swift: as? UIImage",
]

PICTURES_PREPARED_IN_THE_SANDBOX = [
    "Shared/Views/Chat/ComposeMessage/ComposeView.swift: UIImage(data:",
]

VIDEO_FRAMES = [
    "SimpleXChat/ImageUtils.swift: copyCGImage",
]

TESTS = {"SimpleX Snapshots", "SimpleX Unit Tests", "Tests iOS"}

ios = Path(__file__).resolve().parents[1]
found = []
for path in sorted(ios.rglob("*.swift")):
    name = path.relative_to(ios)
    if name.parts[0] in TESTS:
        continue
    for line in path.read_text().splitlines():
        if not line.lstrip().startswith("//"):
            found += [f"{name.as_posix()}: {m.group(0)}" for m in DECODE.finditer(line)]
allowed = BUNDLED_PICTURES + PICKED_PICTURES_OF_OTHER_FORMATS + SHARED_SCREENSHOTS + CAMERA_PHOTOS + PICTURES_PREPARED_IN_THE_SANDBOX + VIDEO_FRAMES
unexpected = [f for f in sorted(set(found)) if found.count(f) > allowed.count(f)]
missing = [a for a in sorted(set(allowed)) if found.count(a) < allowed.count(a)]
for site in unexpected:
    print(f"the platform decodes a picture at {site}: decode it in the core's picture sandbox, or list the site here")
for site in missing:
    print(f"listed but not found: {site}")
if not unexpected and not missing:
    print(f"{len(found)} platform decodes, all at the listed sites")
sys.exit(1 if unexpected or missing else 0)

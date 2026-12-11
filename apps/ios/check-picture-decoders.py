#!/usr/bin/env python3

import re
import sys
from collections import Counter
from pathlib import Path

DECODERS = re.compile(
    r"UIImage(?:\.init)?\((?:data|contentsOfFile):"
    r"|\bCGImageSource[A-Za-z]+\("
    r"|\bCIImage\((?:data|contentsOf):"
    r"|\b(?:can)?[Ll]oadObject\(ofClass: *UIImage"
    r"|UIPasteboard\.general\.images?\b(?! *=)"
    r"|\bAVAssetImageGenerator\("
    r"|\bLPMetadataProvider\("
    r"|\bWKWebView\("
    r"|\bPHImageManager\b"
    r"|\bQLThumbnailGenerator\b"
    r"|\bUNNotificationAttachment\("
    r"|\bAsyncImage\("
    r"|NSAttributedString\.DocumentType\.html"
    r"|\bimageWith(?:Data|ContentsOfFile):"
    r"|CGImageCreateWith(?:JPEG|PNG)DataProvider"
    r"|CGImage\((?:jpeg|png)DataProviderSource"
    r"|NSTextAttachment\(data:"
)

ALLOWED = {
    ("apps/ios/SimpleXChat/ImageUtils.swift", "CGImageSourceCreateWithURL("): "a picked file in a format the core does not decode, status 1",
    ("apps/ios/SimpleXChat/ImageUtils.swift", "CGImageSourceCreateThumbnailAtIndex("): "a picked file in a format the core does not decode, status 1",
    ("apps/ios/SimpleXChat/ImageUtils.swift", "AVAssetImageGenerator("): "the first frame of a video the user picks or shares",
    ("apps/ios/SimpleXChat/ImageUtils.swift", "LPMetadataProvider("): "the metadata of a link preview, whose picture the core decodes",
    ("apps/ios/Shared/Views/UserSettings/NetworkAndServers/ConditionsWebView.swift", "WKWebView("): "the usage conditions of the core, and Markdown files whose pictures the app encodes from the core's pixels",
}
TESTS = {"SimpleX Unit Tests", "SimpleX SE Tests", "SimpleX Snapshots", "Tests iOS"}

ios = Path(__file__).parent
root = ios.parents[1]
found = Counter()
for path in sorted(ios.rglob("*")):
    if path.suffix not in {".swift", ".m", ".h", ".c"} or TESTS & set(path.relative_to(ios).parts):
        continue
    name = path.relative_to(root).as_posix()
    for number, line in enumerate(path.read_text(errors="replace").splitlines(), 1):
        if not line.lstrip().startswith("//"):
            for decoder in DECODERS.findall(line):
                found[(name, decoder)] += 1
                print(f"{name}:{number}: {decoder} {ALLOWED.get((name, decoder), 'NOT ALLOWED')}")
errors = [f"{name}: {decoder} is not an allowed platform picture decoder" for name, decoder in found if (name, decoder) not in ALLOWED]
errors += [f"{name}: {decoder} is allowed but not called" for name, decoder in ALLOWED if (name, decoder) not in found]
print("\n".join(errors) or f"{sum(found.values())} calls of platform picture decoders, at {len(ALLOWED)} allowed sites")
sys.exit(1 if errors else 0)

#!/usr/bin/env python3

import hashlib
import json
import sys
from pathlib import Path


def sha256(file: Path) -> str:
    digest = hashlib.sha256()
    with file.open("rb") as f:
        while chunk := f.read(1 << 20):
            digest.update(chunk)
    return digest.hexdigest()


def digests(path: Path) -> dict[str, str]:
    if path.is_file():
        return {path.name: sha256(path)}
    return {file.relative_to(path).as_posix(): sha256(file) for file in sorted(path.rglob("*")) if file.is_file()}


def errors(folder: Path, built: list[str]) -> list[str]:
    if not built or "" in built:
        return ["a build job gave no digests of its files"]
    expected: dict[str, set[str]] = {}
    for files in built:
        for name, digest in json.loads(files).items():
            expected.setdefault(name, set()).add(digest)
    found = digests(folder)
    return [
        *(f"{name}: missing from the artifacts" for name in sorted(expected.keys() - found.keys())),
        *(f"{name}: made by no build job of the run" for name in sorted(found.keys() - expected.keys())),
        *(f"{name}: differs from the file of its build job" for name, digest in found.items() if name in expected and digest not in expected[name]),
    ]


def main(command: str, path: str, *args: str) -> None:
    if command == "print":
        print(f"{args[0]}={json.dumps(digests(Path(path)))}")
    elif command == "check":
        found = errors(Path(path), list(args))
        for error in found:
            print(f"::error::{error}", file=sys.stderr)
        sys.exit(1 if found else 0)
    else:
        sys.exit("usage: digests.py print <file or folder> <output> | check <folder> <digests>...")


if __name__ == "__main__":
    main(*sys.argv[1:])

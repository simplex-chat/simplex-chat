#!/usr/bin/env python3

import json
import re
import subprocess
import sys
import urllib.error
import urllib.request
from datetime import date
from pathlib import Path
from typing import Iterable, NamedTuple, Optional

ROOT = Path(__file__).resolve().parent.parent
REPOSITORY = "https://github.com/simplex-chat/simplex-chat.git"
RECORD = "https://api.github.com/repos/simplex-chat/simplex-chat-test/contents/release.json"
PROPERTIES = "apps/multiplatform/gradle.properties"
PBXPROJ = "apps/ios/SimpleX.xcodeproj/project.pbxproj"
METAINFO = "scripts/flatpak/chat.simplex.simplex.metainfo.xml"
KINDS = ("beta", "stable", "stable new", "tag")
PLATFORMS = ("android", "desktop", "ios")
USAGE = """usage: python3 scripts/release.py beta | stable | stable new [android] [desktop] [ios]
       python3 scripts/release.py tag
"""
TAG = re.compile(r"v(\d+)\.(\d+)\.(\d+)(?:-beta\.(\d+))?")
NAME = re.compile(r"(\d+)\.(\d+)(?:\.(\d+))?(?:-beta\.(\d+))?")
FLATPAK_RELEASE = re.compile(r'^ *<releases>\r?\n( *<release version="([^"]*)" date="[^"]*">\r?\n.*?^ *</release>\r?\n)', re.M | re.S)
NEW_IN = re.compile(r"New in v\d+(?:\.\d+)*(?:-v?\d+(?:\.\d+)*)?")


class Failure(Exception):
    pass


class Version(NamedTuple):
    major: int
    minor: int
    patch: int
    beta: Optional[int]

    @property
    def ios_name(self) -> str:
        return f"{self.major}.{self.minor}" + (f".{self.patch}" if self.patch else "")

    @property
    def name(self) -> str:
        return self.ios_name + ("" if self.beta is None else f"-beta.{self.beta}")

    @property
    def tag(self) -> str:
        return f"v{self.major}.{self.minor}.{self.patch}" + ("" if self.beta is None else f"-beta.{self.beta}")

    def order(self) -> tuple:
        return (self.major, self.minor, self.patch, self.beta is None, self.beta or 0)


class Builds(NamedTuple):
    android: int
    desktop: int
    ios: int


def parse_version(pattern: re.Pattern, text: str) -> Optional[Version]:
    match = pattern.fullmatch(text)
    if not match:
        return None
    major, minor, patch, beta = match.groups()
    return Version(int(major), int(minor), int(patch or 0), None if beta is None else int(beta))


def tag_version(tag: str) -> Optional[Version]:
    version = parse_version(TAG, tag)
    return version if version and version.tag == tag else None


def name_version(name: str) -> Optional[Version]:
    version = parse_version(NAME, name)
    return version if version and version.name == name else None


def git(*args: str) -> str:
    result = subprocess.run(["git", *args], cwd=ROOT, capture_output=True, text=True)
    if result.returncode != 0:
        raise Failure(f"git {' '.join(args)}: {result.stderr.strip()}")
    return result.stdout


def run_script(*args: str) -> None:
    result = subprocess.run(args, cwd=ROOT, capture_output=True, text=True)
    sys.stderr.write(result.stdout + result.stderr)
    if result.returncode != 0:
        raise Failure(f"{args[0]} failed")


def release_commits() -> dict[Version, str]:
    commits = {}
    for line in git("ls-remote", "--tags", REPOSITORY, "v*").splitlines():
        commit, ref = line.split("\t")
        tag = ref.removeprefix("refs/tags/")
        version = tag_version(tag.removesuffix("^{}"))
        if version and (tag.endswith("^{}") or version not in commits):
            commits[version] = commit
    return commits


def last_stable(versions: Iterable[Version]) -> Optional[Version]:
    return max((v for v in versions if v.beta is None), key=Version.order, default=None)


def open_beta(versions: Iterable[Version], stable: Optional[Version]) -> Optional[Version]:
    betas = [v for v in versions if v.beta is not None and (stable is None or v[:2] > stable[:2])]
    return max(betas, key=Version.order, default=None)


def next_version(kind: str, stable: Optional[Version], beta: Optional[Version]) -> Version:
    if kind == "beta":
        if beta:
            return beta._replace(beta=beta.beta + 1)
        if stable:
            return Version(stable.major, stable.minor + 1, 0, 0)
        raise Failure(f"no release tags in {REPOSITORY}")
    if kind == "stable new":
        if beta:
            return beta._replace(beta=None)
        raise Failure(f"no beta after the last stable release, {stable.tag if stable else 'none'}")
    if stable:
        return stable._replace(patch=stable.patch + 1)
    raise Failure(f"no stable release tags in {REPOSITORY}")


def one(name: str, values: list[str]) -> str:
    if len(set(values)) != 1:
        raise Failure(f"expected one value of {name}, found: {', '.join(values) or 'none'}")
    return values[0]


def property_value(properties: str, key: str) -> str:
    return one(key, re.findall(rf"^{re.escape(key)}=([^\r\n]*)", properties, re.M))


def builds(properties: str, pbxproj: str) -> Builds:
    return Builds(
        int(one("android.version_code", re.findall(r"^android\.version_code=(\d+)\r?$", properties, re.M))),
        int(one("desktop.version_code", re.findall(r"^desktop\.version_code=(\d+)\r?$", properties, re.M))),
        int(one("CURRENT_PROJECT_VERSION", re.findall(r"^\s*CURRENT_PROJECT_VERSION = (\d+);\r?$", pbxproj, re.M))),
    )


def committed(revision: str, file: str) -> str:
    return git("show", f"{revision}:{file}")


def committed_builds(revision: str) -> Builds:
    return builds(committed(revision, PROPERTIES), committed(revision, PBXPROJ))


def recorded_builds() -> Optional[Builds]:
    request = urllib.request.Request(RECORD, headers={"Accept": "application/vnd.github.raw+json", "User-Agent": "simplex-chat-release"})
    try:
        with urllib.request.urlopen(request, timeout=30) as response:
            record = json.load(response)
    except urllib.error.HTTPError as e:
        if e.code == 404:
            return None
        raise Failure(f"release.json of simplex-chat-test is not read: {e}")
    except urllib.error.URLError as e:
        raise Failure(f"release.json of simplex-chat-test is not read: {e.reason}")
    return Builds(record["android"]["version_code"], record["desktop"]["version_code"], record["ios"]["build"])


def stable_android(stable: Version, commit: str) -> int:
    try:
        properties = committed(commit, PROPERTIES)
    except Failure:
        raise Failure(f"the commit of {stable.tag} is not in this clone: git fetch --tags {REPOSITORY}")
    return int(property_value(properties, "android.version_code"))


def next_builds(platforms: list[str], head: Builds, working: Builds, recorded: Optional[Builds], android_floor: int) -> Builds:
    def above(platform: str) -> int:
        number = max(getattr(head, platform), getattr(working, platform), getattr(recorded, platform) if recorded else 0) + 1
        return max(number, android_floor) if platform == "android" else number

    return working._replace(**{platform: above(platform) for platform in platforms})


def subject(version: Version, before: Builds, after: Builds) -> str:
    changed = [f"{platform} {number}" for platform, old, number in zip(Builds._fields, before, after) if number != old]
    return f"{version.name}: {', '.join(changed)}"


def set_property(properties: str, key: str, value: str) -> str:
    return re.sub(rf"^({re.escape(key)}=)[^\r\n]*", lambda match: match[1] + value, properties, flags=re.M)


def set_properties(version: Version, numbers: Builds, platforms: list[str]) -> None:
    path = ROOT / PROPERTIES
    properties = path.read_bytes().decode()
    for platform in ("android", "desktop"):
        if platform in platforms:
            properties = set_property(properties, f"{platform}.version_name", version.name)
            properties = set_property(properties, f"{platform}.version_code", str(getattr(numbers, platform)))
    path.write_bytes(properties.encode())


def flatpak_metainfo(version: Version) -> str:
    metainfo = (ROOT / METAINFO).read_bytes().decode()
    latest = FLATPAK_RELEASE.search(metainfo)
    if latest is None:
        raise Failure(f"{METAINFO} has no release to copy")
    release = version.tag.removeprefix("v")
    if latest[2] == release:
        return metainfo
    entry = re.sub(r'version="[^"]*" date="[^"]*"', f'version="{release}" date="{date.today().isoformat()}"', latest[1], count=1)
    entry = NEW_IN.sub(f"New in v{version.major}.{version.minor}" + (f"-{version.name}" if version.patch else ""), entry, count=1)
    return metainfo[: latest.start(1)] + entry + metainfo[latest.start(1) :]


def assign(kind: str, platforms: list[str]) -> str:
    commits = release_commits()
    stable = last_stable(commits)
    version = next_version(kind, stable, open_beta(commits, stable))
    android_floor = stable_android(stable, commits[stable]) + 2 if stable else 0
    head = committed_builds("HEAD")
    working = builds((ROOT / PROPERTIES).read_text(), (ROOT / PBXPROJ).read_text())
    numbers = next_builds(platforms, head, working, recorded_builds(), android_floor)
    metainfo = flatpak_metainfo(version) if version.beta is None and "desktop" in platforms else None
    if "ios" in platforms:
        run_script("scripts/ios/update-pbxproj.sh")
        run_script("scripts/ios/update-version.sh", str(numbers.ios), version.ios_name)
    set_properties(version, numbers, platforms)
    if metainfo is not None:
        (ROOT / METAINFO).write_bytes(metainfo.encode())
    return subject(version, head, numbers)


def release_tag() -> str:
    properties = committed("HEAD", PROPERTIES)
    name = property_value(properties, "android.version_name")
    desktop_name = property_value(properties, "desktop.version_name")
    version = name_version(name)
    if version is None or desktop_name != name:
        raise Failure(f"HEAD has no release version: android {name}, desktop {desktop_name}")
    if property_value(committed("HEAD^", PROPERTIES), "android.version_name") == name:
        raise Failure(f"HEAD is not the release commit of {name}: its parent has the same version")
    expected = subject(version, committed_builds("HEAD^"), committed_builds("HEAD"))
    if git("log", "-1", "--format=%s", "HEAD").strip() != expected:
        raise Failure(f"HEAD is not the release commit of {name}: its subject is not {expected}")
    if version in release_commits() or git("tag", "-l", version.tag).strip():
        raise Failure(f"{version.tag} exists")
    signing = ["-s"] if git("config", "--default", "", "--get", "user.signingkey").strip() else []
    git("tag", *signing, "-m", "", version.tag)
    return version.tag


def main(args: list[str]) -> int:
    kind = "stable new" if args[:2] == ["stable", "new"] else " ".join(args[:1])
    named = args[len(kind.split()):]
    allowed = () if kind == "tag" else PLATFORMS
    if kind not in KINDS or not set(named) <= set(allowed):
        sys.stderr.write(USAGE)
        return 2
    try:
        print(release_tag() if kind == "tag" else assign(kind, [p for p in PLATFORMS if p in named or not named]))
    except Failure as e:
        print(f"error: {e}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))

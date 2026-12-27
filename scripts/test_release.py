#!/usr/bin/env python3

import contextlib
import datetime
import io
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
import urllib.error
from pathlib import Path
from unittest import mock

SCRIPTS = Path(__file__).resolve().parent
sys.path.insert(0, str(SCRIPTS))
import release  # noqa: E402

OLD_CORE = "7.1.7.0-OLD"
NEW_CORE = "7.2.0.0-NEW"
LIBRARIES = "apps/ios/Libraries/ios"
TODAY = "2026-12-27"


def properties(android: int, desktop: int, name: str) -> str:
    return (
        "kotlin.jvm.target=11\n"
        "\n"
        f"android.version_name={name}\n"
        f"android.version_code={android}\n"
        "\n"
        f"desktop.version_name={name}\n"
        f"desktop.version_code={desktop}\n"
    )


def pbxproj(build: int, version: str, core: str = OLD_CORE) -> str:
    settings = "".join(f"\t\t\t\tCURRENT_PROJECT_VERSION = {build};\n\t\t\t\tMARKETING_VERSION = {version};\n" for _ in range(10))
    libraries = "".join(f"\t\t\t\tlibHSsimplex-chat-{core}{suffix}.a,\n" for suffix in ["", "-ghc9.14.2"] for _ in range(4))
    return settings + libraries


def flatpak_entry(version: str, date: str, new_in: str) -> str:
    return (
        f'    <release version="{version}" date="{date}">\n'
        '      <url type="details">https://simplex.chat/blog/</url>\n'
        "      <description>\n"
        f"        <p>New in {new_in}:</p>\n"
        "        <p>Notes.</p>\n"
        "      </description>\n"
        "    </release>\n"
    )


def metainfo(*entries: str) -> str:
    releases = "".join(entries) + flatpak_entry("7.1.10", "2026-12-18", "v7.1-7.1.10")
    return f"<component>\n  <releases>\n{releases}  </releases>\n</component>\n"


class Repo:
    def __init__(self, path: Path):
        self.path = path

    def git(self, *args: str) -> str:
        return subprocess.run(["git", *args], cwd=self.path, check=True, capture_output=True, text=True).stdout.strip()

    def write(self, file: str, text: str) -> None:
        (self.path / file).parent.mkdir(parents=True, exist_ok=True)
        (self.path / file).write_text(text)

    def read(self, file: str) -> str:
        return (self.path / file).read_text()

    def release(self, android: int, desktop: int, ios: int, name: str, ios_name: str, subject: str) -> str:
        self.write(release.PROPERTIES, properties(android, desktop, name))
        self.write(release.PBXPROJ, pbxproj(ios, ios_name))
        self.git("add", "-A")
        self.git("commit", "-q", "-m", subject)
        return self.git("rev-parse", "HEAD")


class ReleaseTest(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.tmp = Path(directory.name)
        (self.tmp / "home").mkdir()
        environment = mock.patch.dict(os.environ, {"HOME": str(self.tmp / "home"), "GIT_CONFIG_GLOBAL": str(self.tmp / "gitconfig"), "GIT_CONFIG_NOSYSTEM": "1"})
        environment.start()
        self.addCleanup(environment.stop)
        (self.tmp / "gitconfig").write_text("[user]\n\tname = t\n\temail = t@t\n[init]\n\tdefaultBranch = master\n")
        self.upstream = Repo(self.tmp / "upstream")
        self.upstream.path.mkdir()
        self.upstream.git("init", "-q")
        for script in ["update-version.sh", "update-pbxproj.sh"]:
            (self.upstream.path / "scripts/ios").mkdir(parents=True, exist_ok=True)
            shutil.copy2(SCRIPTS / "ios" / script, self.upstream.path / "scripts/ios" / script)
        self.upstream.write(release.METAINFO, metainfo())
        self.upstream.release(407, 180, 378, "7.1.9", "7.1.9", "7.1.9: android 407, desktop 180, ios 378")
        self.upstream.git("tag", "-m", "", "v7.1.9")
        self.stable = self.upstream.release(409, 181, 379, "7.1.10", "7.1.10", "7.1.10: android 409, desktop 181, ios 379")
        self.upstream.git("tag", "v7.1.10")
        self.repo = Repo(self.tmp / "clone")
        subprocess.run(["git", "clone", "-q", str(self.upstream.path), str(self.repo.path)], check=True)
        self.prepare_core()
        self.recorded = release.Builds(416, 188, 386)
        today = mock.Mock(today=lambda: datetime.date.fromisoformat(TODAY))
        for name, value in {"ROOT": self.repo.path, "REPOSITORY": str(self.upstream.path), "date": today}.items():
            patch = mock.patch.object(release, name, value)
            patch.start()
            self.addCleanup(patch.stop)
        recorded = mock.patch.object(release, "recorded_builds", lambda: self.recorded)
        recorded.start()
        self.addCleanup(recorded.stop)

    def prepare_core(self) -> None:
        for suffix in ["", "-ghc9.14.2"]:
            self.repo.write(f"{LIBRARIES}/libHSsimplex-chat-{NEW_CORE}{suffix}.a", "")

    def run_release(self, *args: str) -> tuple[int, str, str]:
        stdout, stderr = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(stderr):
            code = release.main(list(args))
        return code, stdout.getvalue(), stderr.getvalue()

    def assert_files(self, android: int, desktop: int, ios: int, name: str, ios_name: str, core: str = NEW_CORE, flatpak: tuple = ()) -> None:
        self.assertEqual(self.repo.read(release.PROPERTIES), properties(android, desktop, name))
        self.assertEqual(self.repo.read(release.PBXPROJ), pbxproj(ios, ios_name, core))
        self.assertEqual(self.repo.read(release.METAINFO), metainfo(*flatpak))

    def assert_unchanged(self) -> None:
        self.assertEqual(self.repo.git("status", "--porcelain", "--untracked-files=no"), "")

    def tags(self) -> list[str]:
        return self.repo.git("tag", "-l").splitlines()

    def upstream_release(self, android: int, desktop: int, ios: int, name: str, ios_name: str, tag: str) -> None:
        subject = release.subject(release.name_version(name), release.Builds(0, 0, 0), release.Builds(android, desktop, ios))
        self.upstream.release(android, desktop, ios, name, ios_name, subject)
        self.upstream.git("tag", "-m", "", tag)

    def test_beta_after_a_stable_release_assigns_the_first_beta_of_the_next_version_above_the_alphas(self):
        self.assertEqual(self.run_release("beta")[:2], (0, "7.2-beta.0: android 417, desktop 189, ios 387\n"))
        self.assert_files(417, 189, 387, "7.2-beta.0", "7.2")
        self.assertEqual(self.repo.git("rev-parse", "HEAD"), self.stable)
        self.assertEqual(self.tags(), ["v7.1.10", "v7.1.9"])

    def test_beta_after_a_beta_raises_the_beta_number(self):
        self.upstream_release(417, 189, 387, "7.2-beta.0", "7.2", "v7.2.0-beta.0")
        self.repo.git("pull", "-q")
        self.recorded = release.Builds(417, 189, 387)
        self.assertEqual(self.run_release("beta")[:2], (0, "7.2-beta.1: android 418, desktop 190, ios 388\n"))
        self.assert_files(418, 190, 388, "7.2-beta.1", "7.2")

    def test_stable_new_releases_the_version_of_the_open_beta(self):
        self.upstream_release(420, 192, 390, "7.2-beta.3", "7.2", "v7.2.0-beta.3")
        self.repo.git("pull", "-q")
        self.assertEqual(self.run_release("stable", "new")[:2], (0, "7.2: android 421, desktop 193, ios 391\n"))
        self.assert_files(421, 193, 391, "7.2", "7.2", flatpak=(flatpak_entry("7.2.0", TODAY, "v7.2"),))

    def test_stable_raises_the_patch_of_the_last_stable_release_two_above_its_android_code(self):
        self.upstream_release(420, 192, 390, "7.2-beta.3", "7.2", "v7.2.0-beta.3")
        self.repo.git("fetch", "-q", "--tags")
        self.recorded = None
        self.assertEqual(self.run_release("stable")[:2], (0, "7.1.11: android 411, desktop 182, ios 380\n"))
        self.assert_files(411, 182, 380, "7.1.11", "7.1.11", flatpak=(flatpak_entry("7.1.11", TODAY, "v7.1-7.1.11"),))

    def test_beta_is_two_above_a_stable_release_made_on_another_branch(self):
        self.upstream_release(417, 189, 387, "7.2-beta.0", "7.2", "v7.2.0-beta.0")
        self.repo.git("pull", "-q")
        self.upstream.git("checkout", "-q", "-b", "stable", "v7.1.10")
        self.upstream_release(421, 193, 391, "7.1.11", "7.1.11", "v7.1.11")
        self.repo.git("fetch", "-q", "--tags")
        self.recorded = release.Builds(418, 190, 388)
        self.assertEqual(self.run_release("beta")[:2], (0, "7.2-beta.1: android 423, desktop 191, ios 389\n"))

    def test_a_stable_release_whose_commit_is_not_fetched_changes_nothing(self):
        self.upstream_release(421, 193, 391, "7.1.11", "7.1.11", "v7.1.11")
        code, stdout, stderr = self.run_release("beta")
        self.assertEqual((code, stdout), (1, ""))
        self.assertEqual(stderr, f"error: the commit of v7.1.11 is not in this clone: git fetch --tags {self.upstream.path}\n")
        self.assert_unchanged()

    def test_a_second_run_raises_only_the_numbers_of_the_named_platforms(self):
        self.run_release("beta")
        self.assertEqual(self.run_release("beta", "ios")[:2], (0, "7.2-beta.0: android 417, desktop 189, ios 388\n"))
        self.assert_files(417, 189, 388, "7.2-beta.0", "7.2")

    def test_release_without_ios_changes_neither_the_ios_project_nor_needs_its_core(self):
        shutil.rmtree(self.repo.path / "apps/ios/Libraries")
        self.recorded = None
        self.assertEqual(self.run_release("stable", "android", "desktop")[:2], (0, "7.1.11: android 411, desktop 182\n"))
        self.assert_files(411, 182, 379, "7.1.11", "7.1.10", OLD_CORE, (flatpak_entry("7.1.11", TODAY, "v7.1-7.1.11"),))

    def test_a_second_run_of_a_stable_release_keeps_its_edited_flatpak_release(self):
        self.run_release("stable")
        edited = self.repo.read(release.METAINFO).replace("Notes.", "Edited notes.", 1)
        self.repo.write(release.METAINFO, edited)
        self.assertEqual(self.run_release("stable")[:2], (0, "7.1.11: android 418, desktop 190, ios 388\n"))
        self.assertEqual(self.repo.read(release.METAINFO), edited)

    def test_a_stable_release_without_desktop_adds_no_flatpak_release(self):
        self.assertEqual(self.run_release("stable", "android", "ios")[:2], (0, "7.1.11: android 417, ios 387\n"))
        self.assertEqual(self.repo.read(release.METAINFO), metainfo())

    def test_a_stable_release_whose_latest_flatpak_release_has_another_form_changes_nothing(self):
        latest = flatpak_entry("7.1.10", "2026-12-18", "v7.1-7.1.10").replace('">', '" type="stable">', 1)
        self.repo.write(release.METAINFO, metainfo(latest))
        self.repo.git("commit", "-q", "-am", "flatpak: release type")
        self.assertEqual(self.run_release("stable"), (1, "", f"error: {release.METAINFO} has no release to copy\n"))
        self.assert_unchanged()

    def test_ios_without_the_prepared_core_changes_nothing(self):
        shutil.rmtree(self.repo.path / "apps/ios/Libraries")
        code, stdout, stderr = self.run_release("beta")
        self.assertEqual((code, stdout), (1, ""))
        self.assertIn("Run prepare.sh first.", stderr)
        self.assertTrue(stderr.endswith("error: scripts/ios/update-pbxproj.sh failed\n"), stderr)
        self.assert_unchanged()

    def test_stable_new_without_an_open_beta_changes_nothing(self):
        self.assertEqual(self.run_release("stable", "new"), (1, "", "error: no beta after the last stable release, v7.1.10\n"))
        self.assert_unchanged()

    def test_tag_tags_the_release_commit_with_its_version(self):
        subject = self.run_release("beta")[1].strip()
        self.repo.git("commit", "-q", "-am", subject)
        self.assertEqual(self.run_release("tag"), (0, "v7.2.0-beta.0\n", ""))
        self.assertEqual(self.repo.git("rev-parse", "v7.2.0-beta.0^{commit}"), self.repo.git("rev-parse", "HEAD"))
        self.assertEqual(self.repo.git("cat-file", "-t", "v7.2.0-beta.0"), "tag")
        self.assertEqual(self.repo.git("tag", "-l", "--format=%(contents)", "v7.2.0-beta.0"), "")

    def test_tag_is_signed_when_git_has_a_signing_key(self):
        subject = self.run_release("beta")[1].strip()
        self.repo.git("commit", "-q", "-am", subject)
        self.repo.git("config", "user.signingkey", "release-key")
        self.repo.git("config", "gpg.program", shutil.which("false"))
        code, stdout, stderr = self.run_release("tag")
        self.assertEqual((code, stdout), (1, ""))
        self.assertIn("gpg failed to sign the data", stderr)
        self.assertEqual(self.tags(), ["v7.1.10", "v7.1.9"])

    def test_tag_fails_on_a_commit_without_a_new_version(self):
        self.repo.write("README.md", "changed")
        self.repo.git("add", "README.md")
        self.repo.git("commit", "-q", "-m", "docs: readme")
        self.assertEqual(self.run_release("tag"), (1, "", "error: HEAD is not the release commit of 7.1.10: its parent has the same version\n"))
        self.assertEqual(self.tags(), ["v7.1.10", "v7.1.9"])

    def test_tag_fails_on_a_release_commit_whose_subject_differs_from_its_numbers(self):
        self.run_release("beta")
        self.repo.git("commit", "-q", "-am", "7.2-beta.0: android 417, desktop 189")
        self.assertEqual(
            self.run_release("tag"),
            (1, "", "error: HEAD is not the release commit of 7.2-beta.0: its subject is not 7.2-beta.0: android 417, desktop 189, ios 387\n"),
        )
        self.assertEqual(self.tags(), ["v7.1.10", "v7.1.9"])

    def test_tag_fails_when_the_repository_has_the_tag(self):
        subject = self.run_release("beta")[1].strip()
        self.repo.git("commit", "-q", "-am", subject)
        self.upstream.git("tag", "v7.2.0-beta.0")
        self.assertEqual(self.run_release("tag"), (1, "", "error: v7.2.0-beta.0 exists\n"))

    def test_tag_fails_on_a_commit_without_a_release_version(self):
        self.repo.write(release.PROPERTIES, properties(410, 182, "7.2.0"))
        self.repo.git("commit", "-q", "-am", "7.2.0: android 410, desktop 182")
        self.assertEqual(self.run_release("tag"), (1, "", "error: HEAD has no release version: android 7.2.0, desktop 7.2.0\n"))

    def test_other_arguments_print_the_usage(self):
        for args in [[], ["stable", "old"], ["tag", "ios"], ["beta", "web"]]:
            with self.subTest(args):
                self.assertEqual(self.run_release(*args), (2, "", release.USAGE))
        self.assert_unchanged()


class RecordTest(unittest.TestCase):
    def test_reads_the_build_numbers_of_release_json(self):
        record = {"android": {"version_name": "7.2", "version_code": 416}, "desktop": {"version_name": "7.2", "version_code": 188}, "ios": {"version_name": "7.2", "build": 386}, "commit": "c1"}
        with mock.patch("urllib.request.urlopen", return_value=io.BytesIO(json.dumps(record).encode())):
            self.assertEqual(release.recorded_builds(), release.Builds(416, 188, 386))

    def test_without_release_json_there_are_no_build_numbers(self):
        with mock.patch("urllib.request.urlopen", side_effect=urllib.error.HTTPError(release.RECORD, 404, "Not Found", None, None)):
            self.assertIsNone(release.recorded_builds())

    def test_a_failed_read_is_an_error(self):
        with mock.patch("urllib.request.urlopen", side_effect=urllib.error.HTTPError(release.RECORD, 403, "Forbidden", None, None)):
            with self.assertRaisesRegex(release.Failure, "release.json of simplex-chat-test is not read: HTTP Error 403: Forbidden"):
                release.recorded_builds()


if __name__ == "__main__":
    unittest.main()

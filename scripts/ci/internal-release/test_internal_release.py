import base64
import hashlib
import io
import json
import os
import plistlib
import re
import shutil
import subprocess
import tarfile
import tempfile
import time
import unittest
import zipfile
from dataclasses import dataclass
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
SCRIPTS = ROOT / "scripts/ci/internal-release"
APP_UPDATER_TEST = ROOT / "apps/multiplatform/common/src/desktopTest/kotlin/chat/simplex/app/AppUpdaterTest.kt"
PROPERTIES = "apps/multiplatform/gradle.properties"
PBXPROJ = "apps/ios/SimpleX.xcodeproj/project.pbxproj"
LIBS = "apps/multiplatform/common/src/commonMain/cpp/desktop/libs"
REPOSITORY = "simplex-chat/simplex-chat"
TEST_REPOSITORY = "simplex-chat/simplex-chat-test"
RUN_URL = "https://github.com/simplex-chat/simplex-chat/actions/runs/1"
RELEASE_URL = "https://github.com/simplex-chat/simplex-chat-test/releases/tag/7.1.5-176"
RUN_JQ = '.workflow_runs[0] | "\\(.status) \\(.conclusion) \\(.html_url) \\(.id)"'
OWN_JARS = {
    "common-jvm-7.1.5.jar": "chat/simplex/common/BuildConfigCommon.class",
    "desktop-jvm-7.1.5-0123456789abcdef.jar": "chat/simplex/desktop/MainKt.class",
    "nanohttpd-2.3.1.jar": "org/nanohttpd/protocols/http/NanoHTTPD.class",
}
DEPENDENCY_JARS = {
    "c-3-1234567890abcdef.jar": "c/C.class",
    "b-1.0-0123456789abcdef0123456789abcdef.jar": "b/B.class",
    "a-2.jar": "a/A.class",
}
PACKAGES = [
    "simplex-desktop-macos-aarch64.dmg",
    "simplex-desktop-ubuntu-22_04-x86_64.deb",
    "simplex-desktop-windows-x86_64.msi",
    "simplex-desktop-x86_64.AppImage",
]
LOGIN_KEYCHAIN = "/Users/runner/Library/Keychains/login.keychain-db"
CERTIFICATE = "distribution certificate"
DISTRIBUTION_IDENTITY = "iPhone Distribution: SimpleX Chat Ltd (5NN7GUYB6T)"
EXPORT_OPTIONS = {
    "method": "app-store-connect",
    "destination": "upload",
    "testFlightInternalTestingOnly": True,
    "manageAppVersionAndBuildNumber": False,
    "teamID": "5NN7GUYB6T",
    "signingStyle": "manual",
    "signingCertificate": hashlib.sha1(CERTIFICATE.encode()).hexdigest().upper(),
    "provisioningProfiles": {
        "chat.simplex.app": "app-profile",
        "chat.simplex.app.SimpleX-NSE": "nse-profile",
        "chat.simplex.app.SimpleX-SE": "se-profile",
    },
}
SERVICE_ACCOUNT_EMAIL = "release@simplex-chat.iam.gserviceaccount.com"
TOKEN_URI = "https://oauth2.googleapis.com/token"
SHARING = "https://androidpublisher.googleapis.com/upload/androidpublisher/v3/applications/internalappsharing/chat.simplex.app/artifacts/bundle"
SHARING_URL = "https://play.google.com/apps/test/RQ4ByNdH0yk/ahAO29uNQZ"
ARTIFACT = {"downloadUrl": SHARING_URL, "certificateFingerprint": "4F:0B:22", "sha256": "0f" * 32}
SCRIPT_PATH = re.compile(r"\bscripts/[\w./-]*[\w-]")
SCRIPT_DIR_PATH = re.compile(r'\$\(dirname "\$0"\)/([\w./-]*[\w-])')
SHELL_SHEBANG = re.compile(r"#!(/bin/(ba)?sh|/usr/bin/env (ba)?sh)\n")
BASH_3_2_MISSING = {
    "inherit_errexit, bash 4.4": r"\binherit_errexit\b",
    "lastpipe, bash 4.2": r"\blastpipe\b",
    "globstar, bash 4.0": r"\bglobstar\b",
    "mapfile, bash 4.0": r"\b(mapfile|readarray)\b",
    "associative arrays, bash 4.0": r"\b(declare|local|typeset)\s+-[A-Za-z]*A",
    "namerefs, bash 4.3": r"\b(declare|local|typeset)\s+-[A-Za-z]*n\b",
    "case modification, bash 4.0": r"\$\{[A-Za-z_][A-Za-z0-9_]*(\[[^]]*\])?[,^]",
    "parameter transformation, bash 4.4": r"\$\{[A-Za-z_][A-Za-z0-9_]*@[QEPAaKULu]\}",
    "|&, bash 4.0": r"\|&",
    "&>>, bash 4.0": r"&>>",
    "coproc, bash 4.0": r"\bcoproc\b",
    "wait -n, bash 4.3": r"\bwait\s+-n\b",
    "EPOCHSECONDS, bash 5.0": r"\bEPOCH(SECONDS|REALTIME)\b",
    "BASHPID, bash 4.0": r"\bBASHPID\b",
    "negative subscripts, bash 4.3": r"\$\{[A-Za-z_][A-Za-z0-9_]*\[-[0-9]",
    "printf %(...)T, bash 4.2": r"%\([^)]*\)T",
}
NUMBERS = {
    "android": {"version_name": "7.1.5", "version_code": 399},
    "desktop": {"version_name": "7.1.5", "version_code": 176},
    "ios": {"version_name": "7.1.5", "build": 373},
}
LAST_RELEASE = ["api", f"repos/{TEST_REPOSITORY}/contents/release.json", "--jq", "{sha, release: (.content | @base64d | fromjson)}"]
WRITE_RELEASE = ["api", "-X", "PUT", f"repos/{TEST_REPOSITORY}/contents/release.json", "--input", "-"]
RECORDED = "::notice title=simplex-chat-test::release.json has the build numbers of 7.1.5-177 or higher\n"

FAKE = r"""#!/bin/bash
set -euo pipefail
shopt -s nullglob
calls=("$FAKE_CALLS"/*)
call=$FAKE_CALLS/$(printf %03d "${#calls[@]}")-NAME
mkdir -p "$call/files"
env -0 > "$call/env"
pwd > "$call/cwd"
cat > "$call/stdin"
: > "$call/argv"
i=0
for arg in "$@"; do
  printf '%s\0' "$arg" >> "$call/argv"
  if [ -f "${arg#@}" ]; then
    cp "${arg#@}" "$call/files/$i"
  fi
  i=$((i + 1))
done
mine=("$FAKE_CALLS"/*-NAME)
response=$FAKE_RESPONSES/NAME/${#mine[@]}
"""
GH = r"""
if [ ! -e "$response" ]; then
  echo "gh: Not Found (HTTP 404)" >&2
  exit 1
fi
filter=.
while [ $# -gt 0 ]; do
  if [ "$1" = --jq ]; then
    filter=$2
  fi
  shift
done
jq -r "$filter" "$response"
"""
CURL = r"""
cat "$response"
[ ! -e "$response.exit" ] || exit "$(cat "$response.exit")"
"""
APKSIGNER = r"""
if [ "$1" = verify ]; then
  echo "Signer #1 certificate DN: CN=SimpleX test"
  echo "Signer #1 certificate SHA-256 digest: 5e0f"
  echo "Signer #1 certificate SHA-1 digest: 9a1b"
  exit 0
fi
while [ $# -gt 1 ]; do
  if [ "$1" = --out ]; then
    out=$2
  fi
  shift
done
{ cat "$1"; echo signed; } > "$out"
"""
KEYTOOL = r"""
while [ $# -gt 1 ]; do
  if [ "$1" = -keystore ]; then
    echo keystore > "$2"
  fi
  shift
done
"""
JARSIGNER = r"""
echo signed >> "${@: -2:1}"
"""
SECURITY = rf"""
case $1 in
  create-keychain)
    : > "$4"
    ;;
  import)
    while IFS= read -r line || [ -n "$line" ]; do
      printf '%s "{DISTRIBUTION_IDENTITY}"\n' "$(printf '%s' "$line" | sha1sum | cut -c1-40 | tr a-f A-F)" >> "$4"
    done < "$2"
    ;;
  find-identity)
    awk '{{ print "  " NR ") " $0 }} END {{ print "     " NR " valid identities found" }}' "$5"
    ;;
  list-keychains)
    if [ $# = 3 ]; then
      echo '    "{LOGIN_KEYCHAIN}"'
    fi
    ;;
  cms)
    jq . "$4" > "$6"
    ;;
esac
"""
PLUTIL = r"""
jq -r --arg key "$2" '.[$key]' "$4"
"""


def properties(
    android: int = 399, desktop: int = 176, android_name: str = "7.1.5", desktop_name: str = "7.1.5"
) -> str:
    return (
        "kotlin.version=2.1.21\n"
        f"android.version_name={android_name}\n"
        f"android.version_code={android}\n"
        "\n"
        f"desktop.version_name={desktop_name}\n"
        f"desktop.version_code={desktop}\n"
        "desktop.ui_update_key=\n"
    )


def pbxproj(builds: tuple[int, ...] = (373, 373, 373), version: str = "7.1.5") -> str:
    return "".join(
        "\t\t\t\tCODE_SIGN_STYLE = Automatic;\n"
        f"\t\t\t\tCURRENT_PROJECT_VERSION = {build};\n"
        f"\t\t\t\tMARKETING_VERSION = {version};\n"
        for build in builds
    )


def numbered(android: int, desktop: int, ios: int, commit: str, name: str = "7.1.5") -> dict:
    return {
        "android": {"version_name": name, "version_code": android},
        "desktop": {"version_name": name, "version_code": desktop},
        "ios": {"version_name": name, "build": ios},
        "commit": commit,
    }


def last_release(numbers: dict) -> dict:
    return {"sha": "blob1", "content": b64(json.dumps(numbers))}


def compact_b64(numbers: dict) -> str:
    return b64(json.dumps(numbers, separators=(",", ":")))


def app_store(version: str) -> dict:
    return {"resultCount": 1, "results": [{"bundleId": "chat.simplex.app", "version": version}]}


def app_ui_base() -> str:
    test = re.search(r'fun testUiBase\(\) \{.*?assertEquals\("([0-9a-f]{64})"', APP_UPDATER_TEST.read_text(), re.S)
    return test[1]


def desktop_app(jars: Path, runtime: Path) -> None:
    (jars / "resources").mkdir(parents=True)
    (jars / "resources/core-hash").write_text("core-1\n")
    for name, entry in {**OWN_JARS, **DEPENDENCY_JARS}.items():
        with zipfile.ZipFile(jars / name, "w") as jar:
            jar.writestr(entry, name)
    (jars / "SimpleX.cfg").write_text(
        "[Application]\n"
        + "".join(f"app.classpath=$APPDIR/{name}\n" for name in sorted({**OWN_JARS, **DEPENDENCY_JARS}))
        + "app.mainclass=chat.simplex.desktop.MainKt\n"
        "\n"
        "[JavaOptions]\n"
        "java-options=-Djpackage.app-version=7.1.4\n"
        "java-options=-Dcompose.application.resources.dir=$APPDIR/resources\n"
    )
    runtime.parent.mkdir(parents=True)
    runtime.write_text('JAVA_VERSION="17.0.13"\n\nMODULES="java.base"\n')


def link_scripts(tree: Path) -> None:
    for directory in ["scripts/ci/internal-release", "scripts/ci/desktop-linux"]:
        (tree / directory).parent.mkdir(parents=True, exist_ok=True)
        (tree / directory).symlink_to(ROOT / directory)


def b64(text: str) -> str:
    return base64.b64encode(text.encode()).decode()


def base64url(text: str) -> bytes:
    return base64.urlsafe_b64decode(text + "=" * (-len(text) % 4))


def der_signature(raw: bytes) -> bytes:
    def integer(value: bytes) -> bytes:
        value = value.lstrip(b"\0")
        value = b"\0" + value if value[0] & 0x80 else value
        return b"\x02" + bytes([len(value)]) + value

    body = integer(raw[:32]) + integer(raw[32:])
    return b"\x30" + bytes([len(body)]) + body


def sha256(file: Path) -> str:
    return hashlib.sha256(file.read_bytes()).hexdigest()


def workflow_jobs(workflow: str) -> list[str]:
    jobs = (ROOT / workflow).read_text().split("\njobs:\n", 1)[1]
    return re.split(r"^  [A-Za-z0-9_-]+:\n", jobs, flags=re.M)[1:]


def macos_scripts() -> set[str]:
    jobs = workflow_jobs(".github/workflows/internal-release.yml")
    jobs += [job for called in re.findall(r"^    uses: \./(\.github/workflows/\S+)$", "".join(jobs), re.M) for job in workflow_jobs(called)]
    pending = {path for job in jobs if re.search(r"runs-on: macos|runner: macos", job) for path in re.findall(SCRIPT_PATH, job)}
    seen: set[str] = set()
    scripts: set[str] = set()
    while pending:
        path = os.path.normpath(pending.pop())
        if path in seen or not (ROOT / path).is_file():
            continue
        seen.add(path)
        text = (ROOT / path).read_text()
        if not SHELL_SHEBANG.match(text):
            continue
        scripts.add(path)
        pending |= set(re.findall(SCRIPT_PATH, text))
        pending |= {str(Path(path).parent / name) for name in re.findall(SCRIPT_DIR_PATH, text)}
    return scripts


def openssl(*args, stdin: bytes | None = None) -> bytes:
    return subprocess.run(["openssl", *map(str, args)], input=stdin, check=True, capture_output=True).stdout


@dataclass(frozen=True)
class Call:
    name: str
    directory: Path

    @property
    def argv(self) -> list[str]:
        return (self.directory / "argv").read_text().split("\0")[:-1]

    @property
    def stdin(self) -> bytes:
        return (self.directory / "stdin").read_bytes()

    @property
    def cwd(self) -> Path:
        return Path((self.directory / "cwd").read_text().removesuffix("\n"))

    def file(self, arg: str) -> bytes:
        return (self.directory / "files" / str(self.argv.index(arg))).read_bytes()

    def env(self, name: str) -> str | None:
        variables = (self.directory / "env").read_text().split("\0")[:-1]
        return dict(variable.split("=", 1) for variable in variables).get(name)


class Repo:
    def __init__(self, path: Path, env: dict[str, str]):
        self.path = path
        self.env = env
        path.mkdir()
        self.git("init", "-q")
        self.git("config", "user.name", "t")
        self.git("config", "user.email", "t@t")

    def git(self, *args: str) -> str:
        return subprocess.run(
            ["git", *args], cwd=self.path, env=self.env, check=True, capture_output=True, text=True
        ).stdout.strip()

    def write(self, file: str, text: str) -> None:
        (self.path / file).parent.mkdir(parents=True, exist_ok=True)
        (self.path / file).write_text(text)

    def read(self, file: str) -> str:
        return (self.path / file).read_text()

    def set_numbers(self, gradle: str = properties(), xcode: str = pbxproj()) -> None:
        self.write(PROPERTIES, gradle)
        self.write(PBXPROJ, xcode)

    def commit(self, message: str) -> str:
        self.git("add", "-A")
        self.git("commit", "-q", "-m", message)
        return self.head()

    def head(self) -> str:
        return self.git("rev-parse", "HEAD")


class ScriptTest(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.tmp = Path(directory.name)
        for name in ["bin", "calls", "responses", "home", "tmp"]:
            (self.tmp / name).mkdir()
        self.env = {
            "PATH": f"{self.tmp / 'bin'}{os.pathsep}{os.environ['PATH']}",
            "HOME": str(self.tmp / "home"),
            "TMPDIR": str(self.tmp / "tmp"),
            "FAKE_CALLS": str(self.tmp / "calls"),
            "FAKE_RESPONSES": str(self.tmp / "responses"),
            "PYTHONDONTWRITEBYTECODE": "1",
        }

    def fake(self, name: str, body: str, script: Path | None = None) -> None:
        script = script or self.tmp / "bin" / name
        script.parent.mkdir(parents=True, exist_ok=True)
        script.write_text(FAKE.replace("NAME", name) + body)
        script.chmod(0o755)

    def respond(self, name: str, *responses) -> None:
        directory = self.tmp / "responses" / name
        directory.mkdir()
        for n, response in enumerate(responses, 1):
            if response is not None:
                (directory / str(n)).write_text(json.dumps(response))

    def run_script(self, script: str, *args, cwd: Path, **env: str) -> subprocess.CompletedProcess:
        return subprocess.run(
            [SCRIPTS / script, *map(str, args)],
            cwd=cwd,
            env={**self.env, **env},
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
        )

    def calls(self, name: str | None = None) -> list[Call]:
        calls = [Call(call.name.split("-", 1)[1], call) for call in sorted((self.tmp / "calls").iterdir())]
        return [call for call in calls if name is None or call.name == name]

    def temporary_files(self) -> list[Path]:
        return list((self.tmp / "tmp").iterdir())


class BuildNumbersTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.fake("gh", GH)
        self.repo = Repo(self.tmp / "repo", self.env)
        self.repo.set_numbers()
        self.commit = self.repo.commit("7.1.5")

    def build_numbers(self, *args: str, **env: str) -> subprocess.CompletedProcess:
        return self.run_script("build-numbers.sh", *args, cwd=self.repo.path, **env)

    def next_numbers(self, last: dict | None, *responses: dict | list, **env: str) -> tuple[dict, str]:
        self.respond("gh", last, *(responses or [{"workflow_runs": []}]))
        result = self.build_numbers("next", **env)
        self.assertEqual((result.returncode, result.stderr), (0, ""))
        self.assertEqual(self.requests()[0], LAST_RELEASE)
        numbers, new = result.stdout.splitlines()
        return json.loads(numbers.removeprefix("numbers=")), new

    def scheduled_runs(self) -> list[str]:
        return ["api", f"repos/{REPOSITORY}/actions/workflows/internal-release.yml/runs?head_sha={self.commit}&event=schedule&status=completed", "--jq", ".workflow_runs[].id"]

    @staticmethod
    def approvals(run: int) -> list[str]:
        return ["api", f"repos/{REPOSITORY}/actions/runs/{run}/approvals", "--jq", "length"]

    def record(self, *responses: dict | None) -> subprocess.CompletedProcess:
        self.respond("gh", *responses)
        return self.build_numbers("record", json.dumps(numbered(400, 177, 374, "c1")))

    def requests(self) -> list[list[str]]:
        return [call.argv for call in self.calls("gh")]

    def written(self) -> list[dict]:
        return [json.loads(call.stdin) for call in self.calls("gh") if call.argv[:2] == ["api", "-X"]]

    def test_show_reads_the_version_names_and_build_numbers(self):
        result = self.build_numbers("show")
        self.assertEqual(json.loads(result.stdout), NUMBERS)

    def test_show_requires_one_value_of_each_number(self):
        self.repo.set_numbers(xcode=pbxproj((373, 374, 373)))
        result = self.build_numbers("show")
        self.assertEqual((result.returncode, result.stdout), (1, ""))
        self.assertEqual(result.stderr, "::error::expected one value of CURRENT_PROJECT_VERSION, found: 373\n374\n")
        self.repo.set_numbers(gradle=properties().replace("desktop.version_code=176\n", ""))
        result = self.build_numbers("show")
        self.assertEqual((result.returncode, result.stdout), (1, ""))
        self.assertEqual(result.stderr, "::error::expected one value of desktop.version_code, found: none\n")

    def test_first_release_is_one_above_master(self):
        self.assertEqual(self.next_numbers(None), (numbered(400, 177, 374, self.commit), "new=true"))

    def test_release_is_one_above_the_last_release(self):
        last = last_release(numbered(405, 180, 378, "c1"))
        self.assertEqual(self.next_numbers(last), (numbered(406, 181, 379, self.commit), "new=true"))

    def test_release_after_a_public_release_is_one_above_master(self):
        self.repo.set_numbers(properties(402, 179, "7.1.6", "7.1.6"), pbxproj((376, 376, 376), "7.1.6"))
        commit = self.repo.commit("7.1.6: android 402, desktop 179, ios 376")
        last = last_release(numbered(401, 178, 375, "c1"))
        self.assertEqual(self.next_numbers(last), (numbered(403, 180, 377, commit, "7.1.6"), "new=true"))

    def test_commit_of_the_last_release_is_not_new(self):
        last = last_release(numbered(400, 177, 374, self.commit))
        self.assertEqual(self.next_numbers(last), (numbered(401, 178, 375, self.commit), "new=false"))
        self.assertEqual(self.requests(), [LAST_RELEASE])

    def test_commit_whose_scheduled_run_reached_the_approval_is_not_new(self):
        last = last_release(numbered(400, 177, 374, "c0"))
        result = self.next_numbers(last, {"workflow_runs": [{"id": 7}, {"id": 8}]}, [], [{"state": "rejected"}])
        self.assertEqual(result, (numbered(401, 178, 375, self.commit), "new=false"))
        self.assertEqual(self.requests(), [LAST_RELEASE, self.scheduled_runs(), self.approvals(7), self.approvals(8)])

    def test_commit_whose_scheduled_runs_ended_before_the_approval_is_new(self):
        last = last_release(numbered(400, 177, 374, "c0"))
        result = self.next_numbers(last, {"workflow_runs": [{"id": 7}]}, [])
        self.assertEqual(result, (numbered(401, 178, 375, self.commit), "new=true"))
        self.assertEqual(self.requests(), [LAST_RELEASE, self.scheduled_runs(), self.approvals(7)])

    def test_next_writes_the_approval_summary_with_the_changes_since_the_last_approved_release(self):
        summary = self.tmp / "summary.md"
        last = last_release(numbered(400, 177, 374, "c0"))
        env = {"GITHUB_STEP_SUMMARY": str(summary), "GITHUB_ACTOR": "epoberezkin", "GITHUB_EVENT_NAME": "schedule", "GITHUB_SERVER_URL": "https://github.com", "SINCE": "c9"}
        self.next_numbers(last, **env)
        self.assertEqual(
            summary.read_text(),
            f"### Internal release of {self.commit}\n"
            "\n"
            "- Started by epoberezkin, event schedule\n"
            f"- Changes since the last approved release: https://github.com/{REPOSITORY}/compare/c9...{self.commit}\n"
            "- Android 7.1.5 (401), desktop 7.1.5 (178), iOS 7.1.5 (375)\n",
        )

    def test_approval_summary_without_an_approved_release_has_no_changes_link(self):
        summary = self.tmp / "summary.md"
        last = last_release(numbered(400, 177, 374, "c0"))
        self.next_numbers(last, GITHUB_STEP_SUMMARY=str(summary), GITHUB_ACTOR="epoberezkin", GITHUB_EVENT_NAME="workflow_dispatch")
        self.assertIn("\n- No approved release to compare with\n", summary.read_text())

    def test_next_fails_when_release_json_is_not_read(self):
        self.respond("gh", {"sha": "blob1", "content": b64("not json")})
        result = self.build_numbers("next")
        self.assertEqual((result.returncode, result.stdout), (1, ""))
        self.assertTrue(result.stderr.startswith(f"::error::release.json of {TEST_REPOSITORY} is not read: "), result.stderr)

    def test_set_writes_the_build_numbers(self):
        for name, ending in {"LF": "\n", "CRLF": "\r\n"}.items():
            with self.subTest(name):
                self.repo.set_numbers(properties().replace("\n", ending), pbxproj().replace("\n", ending))
                result = self.build_numbers("set", json.dumps(numbered(400, 177, 374, "c1")))
                self.assertEqual((result.returncode, result.stdout, result.stderr), (0, "", ""))
                self.assertEqual((self.repo.path / PROPERTIES).read_bytes(), properties(400, 177).replace("\n", ending).encode())
                self.assertEqual((self.repo.path / PBXPROJ).read_bytes(), pbxproj((374, 374, 374)).replace("\n", ending).encode())
                self.assertEqual(self.repo.git("diff", "--name-only").splitlines(), [PBXPROJ, PROPERTIES])

    def test_check_passes_when_the_files_have_the_build_numbers(self):
        self.build_numbers("set", json.dumps(numbered(400, 177, 374, "c1"))).check_returncode()
        result = self.build_numbers("check", json.dumps(numbered(400, 177, 374, "c1")))
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, "", ""))

    def test_check_fails_when_a_file_has_another_build_number(self):
        result = self.build_numbers("check", json.dumps(numbered(400, 177, 374, "c1")))
        self.assertEqual((result.returncode, result.stdout), (1, ""))
        self.assertEqual(result.stderr, "::error::the build numbers are not set to android 400, desktop 177, ios 374\n")
        self.assertEqual(self.repo.git("diff", "--name-only").splitlines(), [])

    def test_set_fails_when_a_build_number_is_not_written(self):
        self.repo.set_numbers(xcode=pbxproj().replace("CURRENT_PROJECT_VERSION = 373;", 'CURRENT_PROJECT_VERSION = "373";', 1))
        result = self.build_numbers("set", json.dumps(numbered(400, 177, 374, "c1")))
        self.assertEqual((result.returncode, result.stdout), (1, ""))
        self.assertEqual(
            result.stderr,
            '::error::expected one value of CURRENT_PROJECT_VERSION, found: "373"\n374\n'
            "::error::the build numbers are not set to android 400, desktop 177, ios 374\n",
        )

    def test_record_writes_release_json_when_absent(self):
        result = self.record(None, {"commit": {"sha": "commit2"}})
        self.assertEqual((result.returncode, result.stdout), (0, "::notice title=simplex-chat-test::release.json has the build numbers of 7.1.5-177\n"))
        self.assertEqual(self.requests(), [LAST_RELEASE, WRITE_RELEASE])
        self.assertEqual(self.written(), [{"message": "7.1.5-177", "content": compact_b64(numbered(400, 177, 374, "c1"))}])

    def test_record_replaces_lower_build_numbers(self):
        result = self.record(last_release(numbered(399, 176, 373, "c0")), {"commit": {"sha": "commit2"}})
        self.assertEqual((result.returncode, result.stdout), (0, "::notice title=simplex-chat-test::release.json has the build numbers of 7.1.5-177\n"))
        self.assertEqual(self.written(), [{"message": "7.1.5-177", "content": compact_b64(numbered(400, 177, 374, "c1")), "sha": "blob1"}])

    def test_record_keeps_the_same_build_numbers(self):
        result = self.record(last_release(numbered(400, 177, 374, "c1")))
        self.assertEqual((result.returncode, result.stdout), (0, RECORDED))
        self.assertEqual(self.requests(), [LAST_RELEASE])

    def test_record_keeps_higher_build_numbers(self):
        result = self.record(last_release(numbered(401, 178, 375, "c2")))
        self.assertEqual((result.returncode, result.stdout), (0, RECORDED))
        self.assertEqual(self.requests(), [LAST_RELEASE])

    def test_record_reads_release_json_again_after_a_refused_write(self):
        result = self.record(last_release(numbered(399, 176, 373, "c0")), None, last_release(numbered(400, 177, 374, "c1")))
        self.assertEqual((result.returncode, result.stdout), (0, RECORDED))
        self.assertEqual(self.requests(), [LAST_RELEASE, WRITE_RELEASE, LAST_RELEASE])

    def test_record_fails_after_three_refused_writes(self):
        result = self.record(*[None] * 6)
        self.assertEqual((result.returncode, result.stdout), (1, ""))
        self.assertTrue(result.stderr.endswith(f"::error::release.json of {TEST_REPOSITORY} is not written\n"), result.stderr)
        self.assertEqual(self.requests(), [LAST_RELEASE, WRITE_RELEASE] * 3)

    def test_record_keeps_the_highest_of_each_build_number(self):
        result = self.record(last_release(numbered(402, 176, 373, "c0")), {"commit": {"sha": "commit2"}})
        self.assertEqual(result.returncode, 0)
        self.assertEqual(self.written(), [{"message": "7.1.5-177", "content": compact_b64(numbered(402, 177, 374, "c1")), "sha": "blob1"}])

    def test_next_fails_on_build_numbers_far_above_master(self):
        self.respond("gh", last_release(numbered(1400, 177, 374, "c0")))
        result = self.build_numbers("next")
        self.assertEqual((result.returncode, result.stdout), (5, ""))
        self.assertIn("release.json has 1400, more than 1000 above 399 in master", result.stderr)

    def test_bump_sets_android_two_above_master_for_f_droid_and_records_the_numbers(self):
        self.repo.set_numbers(properties(android_name="7.1.6", desktop_name="7.1.6"), pbxproj(version="7.1.6"))
        last = last_release(numbered(398, 175, 372, "c0"))
        self.respond("gh", last, last, {"commit": {"sha": "commit2"}})
        result = self.build_numbers("bump")
        self.assertEqual(
            (result.returncode, result.stdout, result.stderr),
            (0, "7.1.6: android 401, desktop 177, ios 374\n", "::notice title=simplex-chat-test::release.json has the build numbers of 7.1.6-177\n"),
        )
        self.assertEqual(self.repo.read(PROPERTIES), properties(401, 177, "7.1.6", "7.1.6"))
        self.assertEqual(self.repo.read(PBXPROJ), pbxproj((374, 374, 374), "7.1.6"))
        self.assertEqual(self.repo.head(), self.commit)
        self.assertEqual(self.written(), [{"message": "7.1.6-177", "content": compact_b64(numbered(401, 177, 374, "c0", "7.1.6")), "sha": "blob1"}])

    def test_bump_changes_no_file_when_the_numbers_are_not_recorded(self):
        last = last_release(numbered(398, 175, 372, "c0"))
        self.respond("gh", last, last, None, last, None, last, None)
        result = self.build_numbers("bump")
        self.assertEqual((result.returncode, result.stdout), (1, ""))
        self.assertEqual(self.repo.git("status", "--porcelain"), "")

    def test_bump_sets_the_build_numbers_one_above_the_last_release(self):
        last = last_release(numbered(405, 180, 378, "c1"))
        self.respond("gh", last, last, {"commit": {"sha": "commit2"}})
        result = self.build_numbers("bump")
        self.assertEqual(
            (result.returncode, result.stdout, result.stderr),
            (0, "7.1.5: android 406, desktop 181, ios 379\n", "::notice title=simplex-chat-test::release.json has the build numbers of 7.1.5-181\n"),
        )
        self.assertEqual(self.repo.read(PROPERTIES), properties(406, 181))
        self.assertEqual(self.repo.read(PBXPROJ), pbxproj((379, 379, 379)))


class EarlierRunTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.fake("gh", GH)
        (self.tmp / "event.json").write_text("{}")
        self.output = self.tmp / "output"
        self.output.write_text("")

    @staticmethod
    def artifact(run: int, created: str, branch: str = "master", repository: int = 1, expired: bool = False) -> dict:
        return {
            "expired": expired,
            "created_at": created,
            "workflow_run": {"id": run, "head_branch": branch, "head_repository_id": repository, "head_sha": f"sha{run}"},
        }

    def earlier_run(self, *responses: dict | None, event: str = "schedule", branch: str = "master") -> subprocess.CompletedProcess:
        self.respond("gh", *responses)
        return self.run_script(
            "../desktop-linux/earlier-run.sh",
            "core-1",
            cwd=self.tmp,
            GITHUB_REPOSITORY=REPOSITORY,
            GITHUB_REPOSITORY_ID="1",
            GITHUB_REF_NAME=branch,
            GITHUB_EVENT_NAME=event,
            GITHUB_SHA="head",
            GITHUB_EVENT_PATH=str(self.tmp / "event.json"),
            GITHUB_OUTPUT=str(self.output),
        )

    @staticmethod
    def workflow_run(path: str, event: str = "push") -> dict:
        return {"path": f".github/workflows/{path}", "event": event}

    @staticmethod
    def checks(run: int) -> list[list[str]]:
        return [
            ["api", f"repos/{REPOSITORY}/actions/runs/{run}", "--jq", '"\\(.path) \\(.event)"'],
            ["api", f"repos/{REPOSITORY}/compare/sha{run}...head", "--jq", ".status"],
        ]

    def requests(self) -> list[list[str]]:
        return [call.argv for call in self.calls("gh")]

    def two_runs(self, branch: str = "master") -> dict:
        return {"artifacts": [self.artifact(1, "2026-11-01T00:00:00Z", branch), self.artifact(2, "2026-11-02T00:00:00Z", branch)]}

    def assert_used(self, result: subprocess.CompletedProcess, run: int | None) -> None:
        line = f"core-1: from run {run}\n" if run else "core-1: not built yet\n"
        self.assertEqual((result.returncode, result.stdout), (0, line))
        self.assertEqual(self.output.read_text(), f"run-id={run}\n" if run else "")

    def test_newest_run_of_this_branch_and_repository_is_used(self):
        artifacts = [
            self.artifact(1, "2026-11-01T00:00:00Z"),
            self.artifact(2, "2026-11-02T00:00:00Z"),
            self.artifact(3, "2026-11-03T00:00:00Z", branch="other"),
            self.artifact(4, "2026-11-04T00:00:00Z", repository=2),
            self.artifact(5, "2026-11-05T00:00:00Z", expired=True),
        ]
        result = self.earlier_run({"artifacts": artifacts}, self.workflow_run("build.yml"), {"status": "ahead"})
        self.assert_used(result, 2)
        self.assertEqual(self.requests(), [["api", f"repos/{REPOSITORY}/actions/artifacts?name=core-1&per_page=100"], *self.checks(2)])

    def test_runs_of_other_workflows_are_not_used(self):
        result = self.earlier_run(self.two_runs(), self.workflow_run("cla.yml"), self.workflow_run("internal-release.yml", "schedule"), {"status": "identical"})
        self.assert_used(result, 1)
        self.assertEqual(self.requests()[1:], [self.checks(2)[0], *self.checks(1)])

    def test_runs_of_other_events_are_not_used(self):
        for event in ["pull_request", "issue_comment", "pull_request_target", "workflow_run"]:
            with self.subTest(event):
                shutil.rmtree(self.tmp / "responses" / "gh", ignore_errors=True)
                shutil.rmtree(self.tmp / "calls")
                (self.tmp / "calls").mkdir()
                self.output.write_text("")
                result = self.earlier_run(self.two_runs(), self.workflow_run("build.yml", event), self.workflow_run("android-emu.yml", "workflow_dispatch"), {"status": "ahead"})
                self.assert_used(result, 1)

    def test_a_pull_request_uses_the_runs_of_its_branch(self):
        result = self.earlier_run(self.two_runs("feature"), self.workflow_run("build.yml", "pull_request"), {"status": "ahead"}, event="pull_request", branch="feature")
        self.assert_used(result, 2)

    def test_runs_of_commits_outside_the_history_are_not_used(self):
        result = self.earlier_run(self.two_runs(), self.workflow_run("android-emu.yml"), {"status": "diverged"}, self.workflow_run("desktop-linux.yml"), {"status": "behind"})
        self.assert_used(result, None)
        self.assertEqual(self.requests()[1:], [*self.checks(2), *self.checks(1)])

    def test_a_failed_request_skips_the_run(self):
        result = self.earlier_run(self.two_runs(), self.workflow_run("ios-sim.yml"), None, None)
        self.assert_used(result, None)
        self.assertEqual(self.requests()[1:], [*self.checks(2), self.checks(1)[0]])

    def test_the_ios_copy_is_the_same_script(self):
        scripts = ROOT / "scripts/ci"
        copy = (scripts / "ios-sim/earlier-run.sh").read_text().replace("ios-sim/earlier-run.sh", "desktop-linux/earlier-run.sh")
        self.assertEqual(copy, (scripts / "desktop-linux/earlier-run.sh").read_text())


class ApprovedRunTest(ScriptTest):
    RUNS = [
        "api",
        f"repos/{REPOSITORY}/actions/workflows/internal-release.yml/runs?status=completed&per_page=100",
        "--jq",
        '.workflow_runs[] | select(.event == "push" or .event == "schedule" or .event == "workflow_dispatch") | "\\(.id):\\(.head_sha)"',
    ]

    def setUp(self):
        super().setUp()
        self.fake("gh", GH)
        self.output = self.tmp / "output"
        self.output.write_text("")

    def approved_run(self, runs: list[tuple[int, str]] | None, *responses: dict | list | None, core: str = "core-1") -> subprocess.CompletedProcess:
        listed = None if runs is None else {"workflow_runs": [{"id": run, "event": event, "head_sha": f"sha{run}"} for run, event in runs]}
        self.respond("gh", listed, *responses)
        return self.run_script("approved-run.sh", *filter(None, [core]), cwd=self.tmp, GITHUB_REPOSITORY=REPOSITORY, GITHUB_OUTPUT=str(self.output))

    @staticmethod
    def approvals(*states: str, environment: str = "internal-release") -> list[dict]:
        return [{"state": state, "environments": [{"name": environment}, {"name": environment}]} for state in states]

    @staticmethod
    def jobs(testflight: str = "success", publish: str = "success") -> dict:
        return {
            "jobs": [
                {"name": "Desktop Windows", "conclusion": "success"},
                {"name": "TestFlight", "conclusion": testflight},
                {"name": "simplex-chat-test release", "conclusion": publish},
            ]
        }

    @staticmethod
    def artifacts(*expired: bool) -> dict:
        return {"artifacts": [{"name": "core-1", "expired": state} for state in expired]}

    @staticmethod
    def checks(run: int, until: str = "approvals") -> list[list[str]]:
        requests = {
            "approvals": [
                "api",
                f"repos/{REPOSITORY}/actions/runs/{run}/approvals",
                "--jq",
                '[.[] | select(any(.environments[]; .name == "internal-release")) | .state] | unique == ["approved"]',
            ],
            "jobs": [
                "api",
                f"repos/{REPOSITORY}/actions/runs/{run}/jobs?filter=latest&per_page=100",
                "--jq",
                'any(.jobs[]; (.name == "TestFlight" or .name == "simplex-chat-test release") and (.conclusion == "success" or .conclusion == "failure"))',
            ],
            "artifacts": ["api", f"repos/{REPOSITORY}/actions/runs/{run}/artifacts?name=core-1", "--jq", "any(.artifacts[]; .expired | not)"],
        }
        return list(requests.values())[: list(requests).index(until) + 1]

    def requests(self) -> list[list[str]]:
        return [call.argv for call in self.calls("gh")]

    def assert_used(self, result: subprocess.CompletedProcess, run: int | None, line: str) -> None:
        self.assertEqual((result.returncode, result.stdout), (0, f"{line}\n"))
        self.assertEqual(self.output.read_text(), f"run-id={run}\n" if run else "")

    def test_core_of_the_last_approved_release_is_used(self):
        result = self.approved_run([(3, "schedule"), (2, "push"), (1, "workflow_dispatch")], [], self.approvals("approved"), self.jobs(), self.artifacts(False))
        self.assert_used(result, 2, "::notice title=core-1::from run 2, the last approved release")
        self.assertEqual(self.requests(), [self.RUNS, *self.checks(3), *self.checks(2, until="artifacts")])

    def test_core_missing_from_the_last_approved_release_is_built(self):
        for artifacts in [self.artifacts(), self.artifacts(True)]:
            with self.subTest(artifacts):
                shutil.rmtree(self.tmp / "responses" / "gh", ignore_errors=True)
                shutil.rmtree(self.tmp / "calls")
                (self.tmp / "calls").mkdir()
                responses = [self.approvals("approved"), self.jobs(), artifacts, self.approvals("approved"), self.jobs(), self.artifacts(False)]
                result = self.approved_run([(2, "schedule"), (1, "schedule")], *responses)
                self.assert_used(result, None, "core-1: not in run 2, the last approved release")
                self.assertEqual(self.requests(), [self.RUNS, *self.checks(2, until="artifacts")])

    def test_releases_with_a_rejection_are_not_used(self):
        responses = [self.approvals("rejected"), self.approvals("approved", "rejected"), self.approvals("approved"), self.jobs(), self.artifacts(False)]
        result = self.approved_run([(3, "schedule"), (2, "schedule"), (1, "push")], *responses)
        self.assert_used(result, 1, "::notice title=core-1::from run 1, the last approved release")
        self.assertEqual(self.requests(), [self.RUNS, *self.checks(3), *self.checks(2), *self.checks(1, until="artifacts")])

    def test_releases_whose_latest_attempt_did_not_reach_the_uploads_are_not_used(self):
        responses = [self.approvals("approved"), self.jobs("cancelled", "skipped"), self.approvals("approved"), self.jobs(), self.artifacts(False)]
        result = self.approved_run([(2, "schedule"), (1, "schedule")], *responses)
        self.assert_used(result, 1, "::notice title=core-1::from run 1, the last approved release")
        self.assertEqual(self.requests(), [self.RUNS, *self.checks(2, until="jobs"), *self.checks(1, until="artifacts")])

    def test_release_with_a_failed_upload_is_used(self):
        result = self.approved_run([(2, "schedule"), (1, "schedule")], self.approvals("approved"), self.jobs("failure", "success"), self.artifacts(False))
        self.assert_used(result, 2, "::notice title=core-1::from run 2, the last approved release")
        self.assertEqual(self.requests(), [self.RUNS, *self.checks(2, until="artifacts")])

    def test_approvals_of_other_environments_are_not_counted(self):
        responses = [self.approvals("approved", environment="app-sim-claude"), self.approvals("approved"), self.jobs(), self.artifacts(False)]
        result = self.approved_run([(2, "workflow_dispatch"), (1, "schedule")], *responses)
        self.assert_used(result, 1, "::notice title=core-1::from run 1, the last approved release")

    def test_runs_of_other_events_are_not_checked(self):
        result = self.approved_run([(3, "pull_request"), (2, "workflow_run"), (1, "schedule")], self.approvals("approved"), self.jobs(), self.artifacts(False))
        self.assert_used(result, 1, "::notice title=core-1::from run 1, the last approved release")
        self.assertEqual(self.requests(), [self.RUNS, *self.checks(1, until="artifacts")])

    def test_failed_request_leaves_the_core_to_be_built(self):
        notice = "::notice title=core-1::{} could not be read: the last approved release is not used\n"
        failures = {
            "the runs of internal-release.yml": (None, [], [self.RUNS]),
            "the approvals of run 2": ([(3, "schedule"), (2, "schedule"), (1, "schedule")], [self.approvals("rejected"), None], [self.RUNS, *self.checks(3), *self.checks(2)]),
            "the jobs of run 2": ([(2, "schedule"), (1, "schedule")], [self.approvals("approved"), None], [self.RUNS, *self.checks(2, until="jobs")]),
            "the artifacts of run 2": ([(2, "schedule"), (1, "schedule")], [self.approvals("approved"), self.jobs(), None], [self.RUNS, *self.checks(2, until="artifacts")]),
        }
        for failed, (runs, responses, requests) in failures.items():
            with self.subTest(failed):
                shutil.rmtree(self.tmp / "responses" / "gh", ignore_errors=True)
                shutil.rmtree(self.tmp / "calls")
                (self.tmp / "calls").mkdir()
                result = self.approved_run(runs, *responses)
                self.assertEqual((result.returncode, result.stdout, self.output.read_text()), (0, notice.format(failed), ""))
                self.assertEqual(self.requests(), requests)

    def test_core_is_built_without_an_approved_release(self):
        result = self.approved_run([(1, "schedule")], [])
        self.assert_used(result, None, "core-1: no approved release")

    def test_carriage_returns_of_gh_are_ignored(self):
        self.fake("gh", GH.replace('jq -r "$filter" "$response"', 'jq -r "$filter" "$response" | perl -pe "s/\\n/\\r\\n/"'))
        result = self.approved_run([(2, "schedule")], self.approvals("approved"), self.jobs(), self.artifacts(False))
        self.assert_used(result, 2, "::notice title=core-1::from run 2, the last approved release")
        self.assertEqual(self.requests(), [self.RUNS, *self.checks(2, until="artifacts")])

    def test_without_a_core_the_commit_of_the_last_approved_release_is_written(self):
        result = self.approved_run([(3, "schedule"), (2, "push")], [], self.approvals("approved"), self.jobs(), core="")
        self.assertEqual((result.returncode, result.stdout, self.output.read_text()), (0, "the last approved release is run 2\n", "sha=sha2\n"))
        self.assertEqual(self.requests(), [self.RUNS, *self.checks(3), *self.checks(2, until="jobs")])

    def test_without_a_core_and_an_approved_release_no_commit_is_written(self):
        result = self.approved_run([(1, "schedule")], [], core="")
        self.assertEqual((result.returncode, result.stdout, self.output.read_text()), (0, "no approved release\n", ""))

    def test_without_a_core_a_failed_request_writes_no_commit(self):
        result = self.approved_run(None, core="")
        notice = "::notice title=Changes::the runs of internal-release.yml could not be read: the last approved release is not used\n"
        self.assertEqual((result.returncode, result.stdout, self.output.read_text()), (0, notice, ""))


class ChangesTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.fake("gh", GH)
        self.repo = Repo(self.tmp / "repo", self.env)
        self.since = self.commit("ui: the change of the last release (#8400)")
        self.output = self.tmp / "output"
        self.output.write_text("")

    def commit(self, message: str) -> str:
        self.repo.write("README.md", message)
        return self.repo.commit(message)

    def changes(self, since: str, *responses: list | None) -> subprocess.CompletedProcess:
        self.respond("gh", *responses)
        return self.run_script(
            "changes.sh", since, cwd=self.repo.path, GITHUB_REPOSITORY=REPOSITORY, GITHUB_SERVER_URL="https://github.com", GITHUB_OUTPUT=str(self.output)
        )

    def releases(self) -> list[dict]:
        return [
            {"tag_name": "7.2-179", "body": f"Internal build of https://github.com/{REPOSITORY}/commit/{'1' * 40}"},
            {"tag_name": "7.2-178", "body": f"Internal build of https://github.com/{REPOSITORY}/commit/{self.since}\n\nAndroid 7.2 (401)"},
            {"tag_name": "7.2-177", "body": None},
        ]

    def written(self) -> str:
        match = re.fullmatch(r"changes<<CHANGES\n(.*)\nCHANGES\n", self.output.read_text(), re.S)
        self.assertIsNotNone(match, self.output.read_text())
        return match[1]

    def test_first_parent_changes_since_the_last_release_are_listed_newest_first(self):
        self.commit("core: a change (#8401)")
        self.repo.git("checkout", "-q", "-b", "feature")
        self.commit("a commit of a merged branch")
        self.repo.git("checkout", "-q", "-")
        self.repo.git("merge", "-q", "--no-ff", "-m", "Merge branch feature", "feature")
        head = self.commit("docs: a guide")
        result = self.changes(self.since, self.releases())
        self.assertEqual((result.returncode, result.stdout), (0, ""))
        self.assertEqual(
            self.written(),
            "Changes since 7.2-178:\n"
            "- docs: a guide\n"
            "- Merge branch feature\n"
            f"- core: a change ({REPOSITORY}#8401)\n"
            f"All changes: https://github.com/{REPOSITORY}/compare/{self.since}...{head}",
        )
        tag = f'first(.[] | select(.body // "" | contains("/commit/{self.since}")) | .tag_name) // ""'
        self.assertEqual([call.argv for call in self.calls("gh")], [["api", f"repos/{TEST_REPOSITORY}/releases?per_page=100", "--jq", tag]])

    def test_list_is_cut_to_50_changes_and_links_all_of_them(self):
        for number in range(1, 56):
            head = self.commit(f"core: change {number}")
        self.changes(self.since, self.releases()).check_returncode()
        lines = self.written().split("\n")
        self.assertEqual(len(lines), 52)
        self.assertEqual(lines[:2], ["Changes since 7.2-178:", "- core: change 55"])
        self.assertEqual(lines[-2:], ["- core: change 6", f"All changes: https://github.com/{REPOSITORY}/compare/{self.since}...{head}"])

    def test_heading_names_the_commit_without_a_release_of_it(self):
        self.commit("core: a change (#8401)")
        for name, responses in {"no release names the commit": [[]], "the releases could not be read": [None]}.items():
            with self.subTest(name):
                shutil.rmtree(self.tmp / "responses" / "gh", ignore_errors=True)
                self.output.write_text("")
                self.changes(self.since, *responses).check_returncode()
                self.assertEqual(self.written().split("\n")[0], f"Changes since {self.since[:9]}:")

    def test_release_of_the_same_commit_lists_no_changes(self):
        self.changes(self.since, self.releases()).check_returncode()
        self.assertEqual(self.written(), "No changes since 7.2-178.")

    def test_without_the_commit_of_the_last_approved_release_no_changes_are_listed(self):
        result = self.changes("")
        notice = "::notice title=Changes::the commit of the last approved release is not known: the release notes list no changes\n"
        self.assertEqual((result.returncode, result.stdout, self.output.read_text()), (0, notice, ""))
        self.assertEqual(self.calls(), [])

    def test_commit_outside_the_history_lists_no_changes(self):
        unknown = "0" * 40
        result = self.changes(unknown)
        notice = f"::notice title=Changes::the history since {unknown} could not be read: the release notes list no changes\n"
        self.assertEqual((result.returncode, result.stdout, self.output.read_text()), (0, notice, ""))
        self.assertEqual(self.calls(), [])


class BuildPassedTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.fake("gh", GH)
        self.fake("sleep", "")
        self.repo = Repo(self.tmp / "repo", self.env)
        self.repo.set_numbers()
        self.repo.commit("7.1.5")
        self.repo.write("README.md", "change")
        self.change = self.repo.commit("change")

    def build_passed(self, *responses: dict | None) -> subprocess.CompletedProcess:
        self.respond("gh", *responses)
        return self.run_script("build-passed.sh", cwd=self.repo.path, GITHUB_REPOSITORY=REPOSITORY, GH_TOKEN="token")

    def requests(self) -> list[list[str]]:
        return [call.argv for call in self.calls("gh")]

    def sleeps(self) -> list[list[str]]:
        return [call.argv for call in self.calls("sleep")]

    @staticmethod
    def runs_request(sha: str) -> list[str]:
        return ["api", f"repos/{REPOSITORY}/actions/workflows/build.yml/runs?head_sha={sha}&event=push", "--jq", RUN_JQ]

    @staticmethod
    def runs(status: str, conclusion: str | None = None) -> dict:
        return {"total_count": 1, "workflow_runs": [{"status": status, "conclusion": conclusion, "html_url": RUN_URL, "id": 1}]}

    def test_passes_when_build_passed_on_the_commit(self):
        result = self.build_passed(self.runs("completed", "success"))
        self.assertEqual((result.returncode, result.stdout), (0, f"build.yml passed on {self.change}: {RUN_URL}\n"))
        self.assertEqual(self.requests(), [self.runs_request(self.change)])

    def test_fails_with_the_failed_jobs_when_build_failed(self):
        jobs = {"jobs": [{"name": "build-linux", "conclusion": "failure"}, {"name": "build-ios", "conclusion": "success"}, {"name": "all-ok", "conclusion": "failure"}]}
        result = self.build_passed(self.runs("completed", "failure"), jobs)
        error = f"::error title=build.yml::build.yml of {self.change}: completed failure {RUN_URL}, failed jobs: build-linux, all-ok\n"
        self.assertEqual((result.returncode, result.stdout), (1, error))
        self.assertEqual(self.requests()[1], ["api", f"repos/{REPOSITORY}/actions/runs/1/jobs?per_page=100", "--jq", '[.jobs[] | select(.conclusion == "failure") | .name] | join(", ")'])

    def test_waits_a_minute_between_requests_while_build_runs(self):
        result = self.build_passed(self.runs("queued"), self.runs("in_progress"), self.runs("completed", "success"))
        self.assertEqual((result.returncode, result.stdout), (0, f"build.yml passed on {self.change}: {RUN_URL}\n"))
        self.assertEqual(self.requests(), [self.runs_request(self.change)] * 3)
        self.assertEqual(self.sleeps(), [["60"], ["60"]])

    def test_fails_when_build_does_not_complete_in_180_requests(self):
        result = self.build_passed(*[self.runs("in_progress")] * 181)
        error = f"::error title=build.yml::build.yml of {self.change}: in_progress null {RUN_URL}\n"
        self.assertEqual((result.returncode, result.stdout), (1, error))
        self.assertEqual(len(self.requests()), 180)

    def test_fails_without_a_build_run(self):
        result = self.build_passed({"total_count": 0, "workflow_runs": []})
        error = f"::error title=build.yml::build.yml of {self.change}: null null null\n"
        self.assertEqual((result.returncode, result.stdout), (1, error))
        self.assertEqual(self.requests(), [self.runs_request(self.change)])


class TestFlightTrainTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.fake("curl", CURL)
        self.repo = Repo(self.tmp / "repo", self.env)
        (self.repo.path / ".git/info/exclude").write_text("/scripts\n")
        (self.repo.path / "scripts").symlink_to(ROOT / "scripts")
        self.output = self.tmp / "output"

    def trains(self, lookups: dict[str, dict | None]) -> dict[str, tuple[int, str, str]]:
        self.respond("curl", *lookups.values())
        results = {}
        for version in lookups:
            self.repo.set_numbers(xcode=pbxproj(version=version))
            self.repo.commit(version)
            self.output.write_text("")
            result = self.run_script("testflight-train.sh", cwd=self.repo.path, GITHUB_OUTPUT=str(self.output))
            results[version] = (result.returncode, self.output.read_text(), result.stdout)
        return results

    def test_train_is_open_above_the_version_in_the_app_store(self):
        results = self.trains({"7.1.5": app_store("7.1.4"), "7.1.10": app_store("7.1.9"), "7.10.0": app_store("7.9.1")})
        self.assertEqual(results, {version: (0, "open=true\n", "") for version in results})

    def test_train_is_closed_up_to_the_version_in_the_app_store(self):
        released = {"7.1.5": "7.1.5", "7.1.6": "7.1.7", "7.1.9": "7.1.10"}
        notice = "::notice title=TestFlight::the App Store has {released}, so the TestFlight train of {version} is closed: the iOS upload is skipped until MARKETING_VERSION is above {released}\n"
        self.assertEqual(
            self.trains({version: app_store(app_store_version) for version, app_store_version in released.items()}),
            {version: (0, "", notice.format(released=app_store_version, version=version)) for version, app_store_version in released.items()},
        )

    def test_train_is_open_for_an_app_missing_from_the_app_store(self):
        self.assertEqual(self.trains({"7.1.5": {"resultCount": 0, "results": []}}), {"7.1.5": (0, "open=true\n", "")})

    def test_failed_lookup_leaves_the_train_open(self):
        self.assertEqual(self.trains({"7.1.5": None}), {"7.1.5": (0, "open=true\n", "")})

    def test_app_store_is_asked_for_the_app(self):
        self.trains({"7.1.5": app_store("7.1.4")})
        self.assertEqual(
            [call.argv for call in self.calls("curl")], [["-fsS", "--retry", "3", "https://itunes.apple.com/lookup?bundleId=chat.simplex.app"]]
        )


class UiZipTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.jars = self.tmp / "app/lib/app"
        runtime = self.tmp / "app/lib/runtime/release"
        desktop_app(self.jars, runtime)
        (self.tmp / PROPERTIES).parent.mkdir(parents=True)
        (self.tmp / PROPERTIES).write_text(properties())
        self.result = self.run_script("ui-zip.py", self.jars, runtime, self.tmp / "out", cwd=self.tmp)

    def test_base_is_the_base_of_the_app_with_the_same_inputs(self):
        self.assertEqual(self.result.returncode, 0)
        self.assertEqual([update.name for update in (self.tmp / "out").iterdir()], [f"simplex-desktop-ui-{app_ui_base()}.zip"])

    def test_zip_has_the_own_jars_and_their_hashes(self):
        [update] = (self.tmp / "out").iterdir()
        with zipfile.ZipFile(update) as z:
            self.assertEqual(z.namelist(), ["ui.json", *sorted(OWN_JARS)])
            manifest = json.loads(z.read("ui.json"))
            for name in OWN_JARS:
                self.assertEqual(z.read(name), (self.jars / name).read_bytes())
        jars = {name: sha256(self.jars / name) for name in OWN_JARS}
        self.assertEqual(manifest, {"version_code": 176, "base": app_ui_base(), "jars": jars})
        self.assertEqual(self.result.stdout, f"{update.name}: {', '.join(sorted(OWN_JARS))}\n")


class BuildCoreTest(ScriptTest):
    def build(self, os_name: str, arch: str) -> tuple[Call, dict[str, bytes]]:
        tree = self.tmp / "tree"
        libs = f"{LIBS}/{os_name}-{arch}"
        self.fake(f"build-lib-{os_name}.sh", f"mkdir -p {libs}\necho core > {libs}/libsimplex\n", tree / f"scripts/desktop/build-lib-{os_name}.sh")
        self.run_script("build-core.sh", os_name, arch, cwd=tree).check_returncode()
        [build] = self.calls()
        with tarfile.open(tree / "core/desktop-core.tar.gz") as core:
            files = {member.name: core.extractfile(member).read() for member in core.getmembers() if member.isfile()}
        return build, files

    def test_mac_core_is_the_library_folder_without_vlc(self):
        build, files = self.build("mac", "aarch64")
        self.assertEqual((build.name, build.argv, build.env("SKIP_VLC")), ("build-lib-mac.sh", [], "1"))
        self.assertEqual(files, {"./libsimplex": b"core\n"})

    def test_windows_core_is_built_with_the_ghc_of_ghcup(self):
        build, files = self.build("windows", "x86_64")
        self.assertEqual((build.name, build.argv, build.env("SKIP_VLC")), ("build-lib-windows.sh", [], "1"))
        self.assertTrue(build.env("PATH").endswith(":/c/ghcup/bin:/c/tools/ghc-*/bin"), build.env("PATH"))
        self.assertEqual(files, {"./libsimplex": b"core\n"})


class BuildLinuxPackagesTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.tree = self.tmp / "tree"
        self.fake("install-core.sh", "", self.tree / "scripts/ci/desktop-linux/install-core.sh")
        self.fake("prepare-vlc-linux.sh", "", self.tree / "scripts/desktop/prepare-vlc-linux.sh")
        self.fake("make-deb-linux.sh", f'cp {LIBS}/linux-*/core-hash "$call/core-hash"\n', self.tree / "scripts/desktop/make-deb-linux.sh")
        self.fake("make-appimage-linux.sh", "", self.tree / "scripts/desktop/make-appimage-linux.sh")

    def build(self, os_version: str, arch: str) -> subprocess.CompletedProcess:
        (self.tree / LIBS / f"linux-{arch}").mkdir(parents=True)
        return self.run_script("build-linux-packages.sh", os_version, arch, "core1", cwd=self.tree)

    def test_ubuntu_22_04_gets_the_deb_and_the_appimage(self):
        self.build("22.04", "x86_64").check_returncode()
        calls = self.calls()
        self.assertEqual(
            [(call.name, call.argv) for call in calls],
            [
                ("install-core.sh", ["core/desktop-core.tar.gz"]),
                ("prepare-vlc-linux.sh", []),
                ("make-deb-linux.sh", []),
                ("make-appimage-linux.sh", []),
            ],
        )
        _, _, deb, appimage = calls
        self.assertEqual((deb.directory / "core-hash").read_text(), "core1\n")
        self.assertEqual((deb.env("SKIP_LIB"), deb.env("ASSETS_DIR")), ("1", "../../assets"))
        self.assertEqual((appimage.env("SKIP_LIB"), appimage.env("ASSETS_DIR")), (None, "../../assets"))

    def test_other_ubuntu_versions_get_the_deb_only(self):
        self.build("24.04", "aarch64").check_returncode()
        self.assertEqual([call.name for call in self.calls()], ["install-core.sh", "prepare-vlc-linux.sh", "make-deb-linux.sh"])
        self.assertEqual((self.tree / LIBS / "linux-aarch64/core-hash").read_text(), "core1\n")


class NameLinuxPackagesTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.tree = self.tmp / "tree"
        link_scripts(self.tree)
        release = self.tree / "apps/multiplatform/release/main"
        (release / "deb").mkdir(parents=True)
        for arch in ["x86_64", "aarch64"]:
            (release / f"deb/simplex_{arch}.deb").write_text(f"deb {arch}\n")
        (release / "SimpleX_Chat-x86_64.AppImage").write_text("AppImage\n")
        app = self.tree / "apps/multiplatform/extracted/opt/simplex"
        desktop_app(app / "lib/app", app / "lib/runtime/release")
        (self.tree / PROPERTIES).write_text(properties())

    def packages(self, os_version: str, arch: str) -> dict[str, bytes]:
        self.run_script("name-linux-packages.sh", cwd=self.tree, OS=os_version, ARCH=arch).check_returncode()
        return {package.name: package.read_bytes() for package in (self.tree / "out").iterdir()}

    def assert_ui_update(self, packages: dict[str, bytes]) -> None:
        with zipfile.ZipFile(io.BytesIO(packages[f"simplex-desktop-ui-{app_ui_base()}.zip"])) as z:
            self.assertEqual(z.namelist(), ["ui.json", *sorted(OWN_JARS)])

    def test_ubuntu_22_04_release_has_the_deb_the_appimage_and_the_ui_update(self):
        packages = self.packages("22.04", "x86_64")
        self.assertEqual(
            sorted(packages),
            ["simplex-desktop-ubuntu-22_04-x86_64.deb", f"simplex-desktop-ui-{app_ui_base()}.zip", "simplex-desktop-x86_64.AppImage"],
        )
        self.assertEqual(packages["simplex-desktop-ubuntu-22_04-x86_64.deb"], b"deb x86_64\n")
        self.assertEqual(packages["simplex-desktop-x86_64.AppImage"], b"AppImage\n")
        self.assert_ui_update(packages)

    def test_other_ubuntu_releases_have_the_deb_and_the_ui_update(self):
        packages = self.packages("24.04", "aarch64")
        self.assertEqual(sorted(packages), ["simplex-desktop-ubuntu-24_04-aarch64.deb", f"simplex-desktop-ui-{app_ui_base()}.zip"])
        self.assertEqual(packages["simplex-desktop-ubuntu-24_04-aarch64.deb"], b"deb aarch64\n")
        self.assert_ui_update(packages)


class BuildMacosDmgTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.tree = self.tmp / "tree"
        link_scripts(self.tree)
        self.fake("prepare-vlc-mac.sh", "", self.tree / "scripts/desktop/prepare-vlc-mac.sh")
        self.fake("build-desktop-mac.sh", f'cp {LIBS}/mac-*/core-hash "$call/core-hash"\n', self.tree / "scripts/ci/build-desktop-mac.sh")
        self.fake("gradlew", 'cp common/src/commonMain/cpp/desktop/libs/mac-*/core-hash "$call/core-hash"\n', self.tree / "apps/multiplatform/gradlew")
        (self.tmp / "libapp-lib.dylib").write_text("core\n")
        (self.tree / "core").mkdir()
        with tarfile.open(self.tree / "core/desktop-core.tar.gz", "w:gz") as core:
            core.add(self.tmp / "libapp-lib.dylib", "./libapp-lib.dylib")
        release = self.tree / "apps/multiplatform/release/main"
        (release / "dmg").mkdir(parents=True)
        (release / "dmg/SimpleX-7.1.5.dmg").write_text("dmg\n")
        contents = release / "app/SimpleX.app/Contents"
        desktop_app(contents / "app", contents / "runtime/Contents/Home/release")
        (self.tree / PROPERTIES).write_text(properties())
        self.zip_line = f"simplex-desktop-ui-{app_ui_base()}.zip: {', '.join(sorted(OWN_JARS))}\n"

    def build(self, arch: str, compose: str, keychain: str) -> subprocess.CompletedProcess:
        return self.run_script(
            "build-macos-dmg.sh", arch, compose, "core1", cwd=self.tree, APPLE_SIMPLEX_SIGNING_KEYCHAIN=keychain, ASSETS_DIR="../../assets", SKIP_LIB="1"
        )

    def assert_release(self, arch: str, compose: str) -> None:
        out = self.tree / "out"
        self.assertEqual(sorted(package.name for package in out.iterdir()), [f"simplex-desktop-macos-{arch}.dmg", f"simplex-desktop-ui-{app_ui_base()}.zip"])
        self.assertEqual((out / f"simplex-desktop-macos-{arch}.dmg").read_text(), "dmg\n")
        with zipfile.ZipFile(out / f"simplex-desktop-ui-{app_ui_base()}.zip") as z:
            self.assertEqual(z.namelist(), ["ui.json", *sorted(OWN_JARS)])
        libs = self.tree / LIBS / f"mac-{arch}"
        self.assertEqual({file.name: file.read_text() for file in libs.iterdir()}, {"libapp-lib.dylib": "core\n", "core-hash": "core1\n"})
        self.assertEqual(os.readlink(self.tree / f"apps/multiplatform/build/links/macos-{compose}"), f"../../common/src/commonMain/cpp/desktop/libs/mac-{arch}/")

    def test_dmg_is_signed_with_the_signing_keychain(self):
        result = self.build("aarch64", "arm64", "keychain")
        self.assertEqual((result.returncode, result.stdout), (0, self.zip_line))
        self.assertEqual([(call.name, call.argv) for call in self.calls()], [("prepare-vlc-mac.sh", []), ("build-desktop-mac.sh", [])])
        [build] = self.calls("build-desktop-mac.sh")
        self.assertEqual((build.directory / "core-hash").read_text(), "core1\n")
        self.assert_release("aarch64", "arm64")

    def test_dmg_is_unsigned_without_the_signing_keychain(self):
        result = self.build("x86_64", "x64", "")
        notice = "::notice title=macOS::APPLE_SIMPLEX_* are not set: the dmg is not signed\n"
        self.assertEqual((result.returncode, result.stdout), (0, notice + self.zip_line))
        self.assertEqual(
            [(call.name, call.argv) for call in self.calls()],
            [("prepare-vlc-mac.sh", []), ("gradlew", ["-Psimplex.assets.dir=../../assets", "packageDmg"])],
        )
        [gradlew] = self.calls("gradlew")
        self.assertEqual(gradlew.cwd, self.tree / "apps/multiplatform")
        self.assertEqual((gradlew.directory / "core-hash").read_text(), "core1\n")
        self.assert_release("x86_64", "x64")


class DigestsTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.downloaded = self.tmp / "downloaded"
        self.downloaded.mkdir()
        self.ubuntu_22_04 = self.built("ubuntu-22_04-x86_64", {"simplex-desktop-ubuntu-22_04-x86_64.deb": "deb 22.04", "simplex-desktop-ui-1.zip": "ui 22.04"})
        self.ubuntu_24_04 = self.built("ubuntu-24_04-x86_64", {"simplex-desktop-ubuntu-24_04-x86_64.deb": "deb 24.04", "simplex-desktop-ui-1.zip": "ui 24.04"})

    def built(self, output: str, files: dict[str, str]) -> str:
        folder = self.tmp / output
        folder.mkdir()
        for name, text in files.items():
            (folder / name).write_text(text)
            (self.downloaded / name).write_text(text)
        result = self.run_script("digests.py", "print", folder, output, cwd=self.tmp)
        result.check_returncode()
        name, digests = result.stdout.removesuffix("\n").split("=", 1)
        self.assertEqual(name, output)
        return digests

    def check(self, *built: str) -> tuple[int, str]:
        result = self.run_script("digests.py", "check", self.downloaded, *built, cwd=self.tmp)
        return result.returncode, result.stderr

    def test_files_of_the_build_jobs_pass_with_a_file_of_either_job_of_its_name(self):
        self.assertEqual(self.check(self.ubuntu_22_04, self.ubuntu_24_04), (0, ""))

    def test_file_of_no_build_job_fails(self):
        (self.downloaded / "packages").mkdir()
        (self.downloaded / "packages/simplex-desktop-ui-2.zip").write_text("ui")
        error = "::error::packages/simplex-desktop-ui-2.zip: made by no build job of the run\n"
        self.assertEqual(self.check(self.ubuntu_22_04, self.ubuntu_24_04), (1, error))

    def test_missing_file_fails(self):
        (self.downloaded / "simplex-desktop-ubuntu-24_04-x86_64.deb").unlink()
        error = "::error::simplex-desktop-ubuntu-24_04-x86_64.deb: missing from the artifacts\n"
        self.assertEqual(self.check(self.ubuntu_22_04, self.ubuntu_24_04), (1, error))

    def test_changed_file_fails(self):
        (self.downloaded / "simplex-desktop-ui-1.zip").write_text("ui")
        error = "::error::simplex-desktop-ui-1.zip: differs from the file of its build job\n"
        self.assertEqual(self.check(self.ubuntu_22_04, self.ubuntu_24_04), (1, error))

    def test_build_job_without_digests_passes_without_its_files(self):
        (self.downloaded / "simplex-desktop-ubuntu-24_04-x86_64.deb").unlink()
        (self.downloaded / "simplex-desktop-ui-1.zip").write_text("ui 22.04")
        self.assertEqual(self.check(self.ubuntu_22_04, ""), (0, ""))

    def test_files_of_a_build_job_without_digests_fail(self):
        (self.downloaded / "simplex-desktop-ui-1.zip").write_text("ui 22.04")
        error = "::error::simplex-desktop-ubuntu-24_04-x86_64.deb: made by no build job of the run\n"
        self.assertEqual(self.check(self.ubuntu_22_04, ""), (1, error))

    def test_missing_folder_of_build_jobs_without_digests_passes(self):
        self.assertEqual(self.run_script("digests.py", "check", self.tmp / "android", "", cwd=self.tmp).returncode, 0)

    def test_digest_of_a_file_is_named_by_the_file_alone(self):
        archive = self.tmp / "ios/SimpleX.xcarchive.zip"
        archive.parent.mkdir()
        archive.write_text("archive")
        (self.tmp / "ios/pkg-ios-aarch64-swift-json.zip").write_text("core")
        result = self.run_script("digests.py", "print", archive, "archive", cwd=self.tmp)
        self.assertEqual(result.stdout, f"archive={json.dumps({'SimpleX.xcarchive.zip': sha256(archive)})}\n")


class ReportTest(ScriptTest):
    @staticmethod
    def needs(**changed: dict) -> dict:
        built = {
            "desktop-linux": {"ubuntu-22_04-x86_64": "{}", "ubuntu-24_04-x86_64": "{}", "ubuntu-22_04-aarch64": "{}", "ubuntu-24_04-aarch64": "{}"},
            "desktop-macos": {"macos-aarch64": "{}", "macos-x86_64": "{}"},
            "desktop-windows": {"windows-x86_64": "{}"},
            "android-build": {"apks": "{}", "bundle": "{}"},
            "ios-build": {"archive": "{}"},
        }
        tested = ["test-android", "test-desktop", "test-ios"]
        return {
            **{job: {"result": "success", "outputs": outputs} for job, outputs in built.items()},
            **{job: {"result": "success", "outputs": {}} for job in tested},
            **changed,
        }

    def report(self, needs: dict, build: str = "success") -> tuple[dict, str]:
        summary = self.tmp / "summary.md"
        result = self.run_script("report.sh", cwd=self.tmp, NEEDS=json.dumps(needs), BUILD_YML=build, GITHUB_STEP_SUMMARY=str(summary))
        self.assertEqual((result.returncode, result.stderr), (0, ""))
        return dict(line.split("=", 1) for line in result.stdout.splitlines()), summary.read_text()

    def test_release_of_every_build_misses_nothing(self):
        outputs, summary = self.report(self.needs())
        self.assertEqual(outputs, {"desktop": "true", "android": "true", "publish": "true", "missing": ""})
        self.assertNotIn("**", summary)

    def test_failed_builds_are_missing_and_failed_tests_are_shown(self):
        needs = self.needs(**{
            "desktop-linux": {"result": "failure", "outputs": {"ubuntu-22_04-x86_64": "{}", "ubuntu-24_04-x86_64": "", "ubuntu-22_04-aarch64": "{}", "ubuntu-24_04-aarch64": "{}"}},
            "desktop-windows": {"result": "failure", "outputs": {}},
            "test-ios": {"result": "failure", "outputs": {}},
        })
        outputs, summary = self.report(needs)
        self.assertEqual(outputs, {"desktop": "true", "android": "true", "publish": "true", "missing": "Ubuntu 24.04 x86_64, Windows"})
        self.assertIn("| Ubuntu 24.04 x86_64 | **not built** |\n", summary)
        self.assertIn("| Windows | **not built** |\n", summary)
        self.assertIn("| Android | built |\n", summary)
        self.assertIn("| iOS | **failure** |\n", summary)
        self.assertIn("| Desktop | success |\n", summary)

    def test_release_without_desktop_and_android_builds_is_not_published(self):
        failed = {job: {"result": "failure", "outputs": {}} for job in ["desktop-linux", "desktop-macos", "desktop-windows", "android-build"]}
        outputs, _ = self.report(self.needs(**failed))
        self.assertEqual(outputs["publish"], "false")
        self.assertEqual(
            outputs["missing"],
            "Ubuntu 22.04 x86_64, Ubuntu 24.04 x86_64, Ubuntu 22.04 aarch64, Ubuntu 24.04 aarch64, macOS aarch64, macOS x86_64, Windows, Android",
        )

    def test_failed_build_yml_is_shown_and_the_release_goes_on(self):
        outputs, summary = self.report(self.needs(), "failure")
        self.assertEqual(outputs, {"desktop": "true", "android": "true", "publish": "true", "missing": ""})
        self.assertIn("| Core, build.yml | **failure** |\n", summary)

    def test_ios_is_not_named_missing_from_the_release_without_it(self):
        outputs, summary = self.report(self.needs(**{"ios-build": {"result": "failure", "outputs": {}}}))
        self.assertEqual(outputs["missing"], "")
        self.assertIn("| iOS | **not built** |\n", summary)

    def test_android_alone_is_published(self):
        failed = {job: {"result": "skipped", "outputs": {}} for job in ["desktop-linux", "desktop-macos", "desktop-windows"]}
        outputs, _ = self.report(self.needs(**failed))
        self.assertEqual((outputs["desktop"], outputs["android"], outputs["publish"]), ("false", "true", "true"))


class CleanUpTest(ScriptTest):
    ARTIFACTS = {
        "artifacts": [
            {"id": 1, "name": "packages-ubuntu-22.04-x86_64"},
            {"id": 2, "name": "android-apks-unsigned"},
            {"id": 3, "name": "android-bundle-unsigned"},
            {"id": 4, "name": "ios-archive-unsigned"},
            {"id": 5, "name": "android-core-arm64-v8a-0f1e"},
            {"id": 6, "name": "android-app"},
            {"id": 7, "name": "desktop-test-report"},
            {"id": 8, "name": "desktop-linux-core-ubuntu-22.04-x86_64-5c8b2c0a6c745bc1-ghc9.6.3-0f1e"},
        ]
    }
    APPROVALS = ["api", f"repos/{REPOSITORY}/actions/runs/9/approvals", "--jq", '[.[] | select(.state == "rejected")] | length']
    DELETED = "packages-ubuntu-22.04-x86_64 is deleted\nandroid-apks-unsigned is deleted\nandroid-bundle-unsigned is deleted\nios-archive-unsigned is deleted\n"

    def setUp(self):
        super().setUp()
        self.fake("gh", GH)

    def clean_up(self, approvals: list, *results: str) -> subprocess.CompletedProcess:
        self.respond("gh", approvals, self.ARTIFACTS, {}, {}, {}, {})
        return self.run_script("clean-up.sh", *results, cwd=self.tmp, GITHUB_REPOSITORY=REPOSITORY, GITHUB_RUN_ID="9")

    def deleted(self) -> list[str]:
        return [call.argv[-1] for call in self.calls("gh") if call.argv[:3] == ["api", "-X", "DELETE"]]

    def test_release_files_are_deleted_after_the_uploads(self):
        for results in [("success", "success"), ("skipped", "success"), ("success", "skipped")]:
            with self.subTest(results):
                shutil.rmtree(self.tmp / "calls", ignore_errors=True)
                shutil.rmtree(self.tmp / "responses" / "gh", ignore_errors=True)
                result = self.clean_up([{"state": "approved"}], *results)
                self.assertEqual((result.returncode, result.stdout, result.stderr), (0, self.DELETED, ""))
                self.assertEqual(self.deleted(), [f"repos/{REPOSITORY}/actions/artifacts/{id}" for id in [1, 2, 3, 4]])

    def test_release_files_are_deleted_after_a_rejection(self):
        result = self.clean_up([{"state": "rejected"}], "failure", "failure")
        self.assertEqual((result.returncode, result.stdout), (0, self.DELETED))
        self.assertEqual(self.calls("gh")[0].argv, self.APPROVALS)

    def test_release_files_are_kept_after_a_failed_or_cancelled_upload(self):
        for results in [("success", "failure"), ("cancelled", "success")]:
            with self.subTest(results):
                shutil.rmtree(self.tmp / "calls", ignore_errors=True)
                shutil.rmtree(self.tmp / "responses" / "gh", ignore_errors=True)
                result = self.clean_up([{"state": "approved"}], *results)
                notice = f"::notice title=Release files::an upload ended with {[r for r in results if r != 'success'][0]}: the release files are kept for a re-run\n"
                self.assertEqual((result.returncode, result.stdout), (0, notice))
                self.assertEqual([call.argv for call in self.calls("gh")], [self.APPROVALS])

    def test_failed_approvals_request_deletes_nothing(self):
        result = self.run_script("clean-up.sh", "failure", "failure", cwd=self.tmp, GITHUB_REPOSITORY=REPOSITORY, GITHUB_RUN_ID="9")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(self.deleted(), [])


class PublishTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.fake("gh", GH)
        for version in ["9.0.0", "35.0.0"]:
            self.fake(f"apksigner-{version}", APKSIGNER, self.tmp / f"android-sdk/build-tools/{version}/apksigner")
        self.repo = Repo(self.tmp / "repo", self.env)
        self.repo.set_numbers()
        self.commit = self.repo.commit("7.1.5")
        (self.repo.path / "scripts").symlink_to(ROOT / "scripts")
        self.desktop = self.tmp / "desktop"
        jars = self.tmp / "app/lib/app"
        runtime = self.tmp / "app/lib/runtime/release"
        desktop_app(jars, runtime)
        self.run_script("ui-zip.py", jars, runtime, self.desktop, cwd=self.repo.path).check_returncode()
        [self.ui_update] = [update.name for update in self.desktop.iterdir()]
        for package in PACKAGES:
            (self.desktop / package).write_text(package)
        self.android = self.tmp / "android"
        self.android.mkdir()
        (self.android / "simplex-aarch64.apk").write_text("aarch64\n")
        (self.android / "simplex-armv7a.apk").write_text("armv7a\n")
        self.release = self.tmp / "release"
        self.key = self.tmp / "ui-update.pem"
        openssl("genpkey", "-algorithm", "ed25519", "-out", self.key)
        self.secrets = {
            "DESKTOP_UI_UPDATE_KEY": self.key.read_text(),
            "ANDROID_TEST_KEYSTORE": b64("test keystore"),
            "ANDROID_TEST_KEYSTORE_PASSWORD": "keystore password",
            "ANDROID_TEST_KEY_ALIAS": "test",
            "SIMPLEX_CHAT_TEST_TOKEN": "test token",
        }
        self.notes = (
            f"Internal build of https://github.com/{REPOSITORY}/commit/{self.commit}\n"
            "\n"
            "Android 7.1.5 (399), desktop 7.1.5 (176), iOS 7.1.5 (373)"
        )
        self.numbers = {**NUMBERS, "commit": self.commit}

    def publish_release(self) -> subprocess.CompletedProcess:
        self.respond("gh", RELEASE_URL)
        return self.publish(**self.secrets)

    def publish(self, **secrets: str) -> subprocess.CompletedProcess:
        return self.run_script(
            "publish.sh",
            self.desktop,
            self.android,
            self.release,
            cwd=self.repo.path,
            GITHUB_REPOSITORY=REPOSITORY,
            GITHUB_SHA=self.commit,
            GITHUB_SERVER_URL="https://github.com",
            GITHUB_STEP_SUMMARY=str(self.tmp / "summary.md"),
            ANDROID_HOME=str(self.tmp / "android-sdk"),
            NUMBERS=json.dumps(self.numbers),
            **secrets,
        )

    def released(self) -> list[str]:
        return sorted(os.listdir(self.release))

    def requests(self) -> list[list[str]]:
        files = [str(self.release / name) for name in self.released()]
        return [["release", "create", "7.1.5-176", *files, "--repo", TEST_REPOSITORY, "--title", "7.1.5-176", "--notes", self.notes]]

    def test_ui_update_signature_passes_the_app_verification(self):
        self.publish_release().check_returncode()
        with zipfile.ZipFile(self.release / self.ui_update) as z:
            self.assertEqual(z.namelist(), ["ui.json", *sorted(OWN_JARS), "ui.json.sig"])
            (self.tmp / "ui.json").write_bytes(z.read("ui.json"))
            (self.tmp / "ui.json.sig").write_bytes(z.read("ui.json.sig"))
        (self.tmp / "app-key.der").write_bytes(openssl("pkey", "-in", self.key, "-pubout", "-outform", "DER"))
        verified = openssl(
            "pkeyutl", "-verify", "-pubin", "-keyform", "DER", "-inkey", self.tmp / "app-key.der",
            "-rawin", "-in", self.tmp / "ui.json", "-sigfile", self.tmp / "ui.json.sig",
        )
        self.assertEqual(verified, b"Signature Verified Successfully\n")

    def test_ui_update_of_another_build_is_not_signed(self):
        self.numbers["desktop"] = {**self.numbers["desktop"], "version_code": 177}
        result = self.publish(**self.secrets)
        self.assertEqual((result.returncode, result.stdout), (1, ""))
        self.assertEqual(result.stderr, f"::error::{self.ui_update}: ui.json has version_code 176, not the release's desktop build 177\n")
        self.assertEqual(self.calls(), [])

    def test_apks_are_signed_with_the_test_key_by_the_newest_apksigner(self):
        self.publish_release().check_returncode()
        self.assertEqual(self.calls("apksigner-9.0.0"), [])
        aarch64, armv7a, verify = self.calls("apksigner-35.0.0")
        keystore = aarch64.argv[aarch64.argv.index("--ks") + 1]
        self.assertEqual(aarch64.file(keystore), b"test keystore")
        key = ["--ks", keystore, "--ks-pass", "env:ANDROID_TEST_KEYSTORE_PASSWORD", "--ks-key-alias", "test", "--key-pass", "env:ANDROID_TEST_KEYSTORE_PASSWORD"]
        self.assertEqual(aarch64.argv, ["sign", "--alignment-preserved", *key, "--out", f"{self.release}/simplex.apk", f"{self.android}/simplex-aarch64.apk"])
        self.assertEqual(armv7a.argv, ["sign", "--alignment-preserved", *key, "--out", f"{self.release}/simplex-armv7a.apk", f"{self.android}/simplex-armv7a.apk"])
        self.assertEqual(verify.argv, ["verify", "--print-certs", f"{self.release}/simplex.apk"])
        self.assertEqual((self.release / "simplex.apk").read_text(), "aarch64\nsigned\n")
        self.assertEqual((self.release / "simplex-armv7a.apk").read_text(), "armv7a\nsigned\n")
        self.assertEqual(self.temporary_files(), [])

    def test_release_is_published_to_simplex_chat_test(self):
        result = self.publish_release()
        self.assertEqual((result.returncode, result.stdout), (0, f"{RELEASE_URL}\n::notice title=simplex-chat-test::7.1.5-176 is published\n"))
        self.assertEqual(self.released(), sorted([*PACKAGES, self.ui_update, "simplex.apk", "simplex-armv7a.apk"]))
        self.assertEqual([call.argv for call in self.calls("gh")], self.requests())
        self.assertEqual({call.env("GH_TOKEN") for call in self.calls("gh")}, {"test token"})
        files = "".join(f"- `{name}`\n" for name in self.released())
        self.assertEqual(
            (self.tmp / "summary.md").read_text(),
            "Signer #1 certificate SHA-256 digest: 5e0f\n"
            "### 7.1.5-176\n"
            "\n"
            f"{self.notes}\n"
            "\n"
            f"{files}"
            "\n"
            "```json\n"
            f"{json.dumps(self.numbers, indent=2)}\n"
            "```\n",
        )

    def test_release_of_the_builds_that_passed_names_the_missing_ones(self):
        (self.desktop / "simplex-desktop-windows-x86_64.msi").unlink()
        shutil.rmtree(self.android)
        self.respond("gh", RELEASE_URL)
        result = self.publish(**self.secrets, MISSING="Windows, Android")
        self.assertEqual(result.returncode, 0)
        self.assertIn("::notice title=Android test APKs::the Android build did not pass: the release has no APKs\n", result.stdout)
        self.assertEqual(self.released(), sorted([*(p for p in PACKAGES if p != "simplex-desktop-windows-x86_64.msi"), self.ui_update]))
        [create] = [call.argv for call in self.calls("gh")]
        self.assertEqual(create[create.index("--notes") + 1], f"{self.notes}\n\nMissing from this release: Windows, Android")
        self.assertEqual(self.calls("apksigner-35.0.0"), [])

    def test_release_notes_list_the_changes_after_the_versions(self):
        changes = f"Changes since 7.1.5-175:\n- core: a change ({REPOSITORY}#8401)\nAll changes: https://github.com/{REPOSITORY}/compare/a...b"
        self.respond("gh", RELEASE_URL)
        self.publish(**self.secrets, CHANGES=changes, MISSING="Windows").check_returncode()
        [create] = [call.argv for call in self.calls("gh")]
        notes = create[create.index("--notes") + 1]
        self.assertEqual(notes, f"{self.notes}\n\n{changes}\n\nMissing from this release: Windows")
        self.assertNotIn("Commits:", notes.split("\n"))

    def test_release_without_desktop_builds_has_the_apks(self):
        shutil.rmtree(self.desktop)
        self.respond("gh", RELEASE_URL)
        self.publish(**self.secrets, MISSING="Windows").check_returncode()
        self.assertEqual(self.released(), ["simplex-armv7a.apk", "simplex.apk"])

    def test_release_notes_link_the_google_play_build(self):
        self.respond("gh", RELEASE_URL)
        self.publish(**self.secrets, PLAY_SHARING_URL=SHARING_URL).check_returncode()
        notes = (
            f"{self.notes}\n\nGoogle Play, internal app sharing, valid for 60 days: {SHARING_URL}\n"
            "Before installing, turn on internal app sharing in the Play Store app: in Settings, About, tap the Play Store version 7 times, then turn on Internal app sharing.\n"
            "Install it only on a device without SimpleX from the Play Store: Google signs it with another key, and Play removes the installed app, with its data, before installing it."
        )
        [create] = [call.argv for call in self.calls("gh") if call.argv[0] == "release"]
        self.assertEqual(create[create.index("--notes") + 1], notes)
        self.assertIn(f"\n{notes}\n", (self.tmp / "summary.md").read_text())

    def test_each_step_without_its_secret_is_skipped_with_a_notice(self):
        result = self.publish(**{name: "" for name in self.secrets})
        self.assertEqual(
            (result.returncode, result.stdout),
            (
                0,
                "::notice title=UI updates::DESKTOP_UI_UPDATE_KEY is not set: the release has no UI updates\n"
                "::notice title=Android test APKs::ANDROID_TEST_KEYSTORE is not set: the release has no APKs\n"
                "::notice title=simplex-chat-test::SIMPLEX_CHAT_TEST_TOKEN is not set: 7.1.5-176 is not published\n",
            ),
        )
        self.assertEqual(self.released(), sorted(PACKAGES))
        self.assertEqual(self.calls(), [])
        self.assertEqual(self.temporary_files(), [])


class TestFlightTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.fake("security", SECURITY)
        self.fake("plutil", PLUTIL)
        self.fake("xcodebuild", "")
        self.archive = self.tmp / "SimpleX.xcarchive"
        self.info = self.archive / "Products/Applications/SimpleX.app/Info.plist"
        self.info.parent.mkdir(parents=True)
        self.info.write_text(json.dumps({"CFBundleVersion": "373"}))
        self.profiles = {name: json.dumps({"UUID": f"{name}-profile"}) for name in ["app", "nse", "se"]}
        self.secrets = {
            "IOS_DISTRIBUTION_CERTIFICATE": b64(CERTIFICATE),
            "IOS_DISTRIBUTION_CERTIFICATE_PASSWORD": "certificate password",
            **{f"IOS_PROFILE_{name.upper()}": b64(profile) for name, profile in self.profiles.items()},
            "APP_STORE_CONNECT_KEY": "-----BEGIN PRIVATE KEY-----\nkey\n-----END PRIVATE KEY-----\n",
            "APP_STORE_CONNECT_KEY_ID": "KEY1",
            "APP_STORE_CONNECT_ISSUER_ID": "issuer1",
        }

    def upload(self, **secrets: str) -> subprocess.CompletedProcess:
        return self.run_script("testflight.sh", self.archive, cwd=self.tmp, GITHUB_OUTPUT=str(self.tmp / "output"), **secrets)

    def test_archive_is_exported_with_the_distribution_identity_and_uploaded(self):
        result = self.upload(**self.secrets)
        self.assertEqual((result.returncode, result.stdout), (0, "::notice title=TestFlight::build 373 is uploaded for internal testing\n"))
        self.assertEqual((self.tmp / "output").read_text(), "build=373\n")
        calls = self.calls()
        keychain = calls[0].argv[-1]
        work = Path(keychain).parent
        self.assertEqual(work.parent, self.tmp / "tmp")
        install_profile = [
            ("security", ["cms", "-D", "-i", f"{work}/profile.mobileprovision", "-o", f"{work}/profile.plist"]),
            ("plutil", ["-extract", "UUID", "raw", f"{work}/profile.plist"]),
        ]
        export = [
            "-exportArchive",
            "-archivePath", str(self.archive),
            "-exportPath", f"{work}/export",
            "-exportOptionsPlist", f"{work}/ExportOptions.plist",
            "-authenticationKeyPath", f"{work}/AuthKey.p8",
            "-authenticationKeyID", "KEY1",
            "-authenticationKeyIssuerID", "issuer1",
        ]
        self.assertEqual(
            [(call.name, call.argv) for call in calls],
            [
                ("security", ["create-keychain", "-p", "", f"{work}/distribution.keychain-db"]),
                ("security", ["set-keychain-settings", keychain]),
                ("security", ["unlock-keychain", "-p", "", keychain]),
                ("security", ["import", f"{work}/distribution.p12", "-k", keychain, "-P", "certificate password", "-T", "/usr/bin/codesign"]),
                ("security", ["set-key-partition-list", "-S", "apple-tool:,apple:", "-s", "-k", "", keychain]),
                ("security", ["find-identity", "-v", "-p", "codesigning", keychain]),
                ("security", ["list-keychains", "-d", "user"]),
                ("security", ["list-keychains", "-d", "user", "-s", keychain, LOGIN_KEYCHAIN]),
                *install_profile * 3,
                ("xcodebuild", export),
                ("plutil", ["-extract", "CFBundleVersion", "raw", str(self.info)]),
                ("security", ["delete-keychain", keychain]),
            ],
        )
        [certificate] = [call.file(f"{work}/distribution.p12") for call in calls if call.argv[0] == "import"]
        self.assertEqual(certificate, CERTIFICATE.encode())
        decoded = [call.file(f"{work}/profile.mobileprovision").decode() for call in calls if call.argv[0] == "cms"]
        self.assertEqual(decoded, list(self.profiles.values()))
        [xcodebuild] = self.calls("xcodebuild")
        self.assertEqual(plistlib.loads(xcodebuild.file(f"{work}/ExportOptions.plist")), EXPORT_OPTIONS)
        self.assertEqual(xcodebuild.file(f"{work}/AuthKey.p8").decode(), self.secrets["APP_STORE_CONNECT_KEY"])
        installed = Path(self.env["HOME"]) / "Library/Developer/Xcode/UserData/Provisioning Profiles"
        self.assertEqual(
            {profile.name: profile.read_text() for profile in installed.iterdir()},
            {f"{name}-profile.mobileprovision": profile for name, profile in self.profiles.items()},
        )
        self.assertEqual(self.temporary_files(), [])

    def test_failed_profile_decode_fails_the_upload(self):
        result = self.upload(**{**self.secrets, "IOS_PROFILE_NSE": b64("not a profile")})
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(result.stdout, "")
        self.assertEqual(
            [(call.name, call.argv[0]) for call in self.calls()],
            [
                ("security", "create-keychain"),
                ("security", "set-keychain-settings"),
                ("security", "unlock-keychain"),
                ("security", "import"),
                ("security", "set-key-partition-list"),
                ("security", "find-identity"),
                ("security", "list-keychains"),
                ("security", "list-keychains"),
                ("security", "cms"),
                ("plutil", "-extract"),
                ("security", "cms"),
                ("security", "delete-keychain"),
            ],
        )
        installed = Path(self.env["HOME"]) / "Library/Developer/Xcode/UserData/Provisioning Profiles"
        self.assertEqual([profile.name for profile in installed.iterdir()], ["app-profile.mobileprovision"])
        self.assertEqual(self.temporary_files(), [])

    def test_certificate_without_one_signing_identity_fails_the_upload(self):
        result = self.upload(**{**self.secrets, "IOS_DISTRIBUTION_CERTIFICATE": b64("first identity\nsecond identity\n")})
        self.assertEqual((result.returncode, result.stdout), (1, ""))
        self.assertRegex(result.stderr, r"\A::error::expected one valid signing identity in IOS_DISTRIBUTION_CERTIFICATE, found: [0-9A-F]{40}\n[0-9A-F]{40}\n\Z")
        self.assertEqual(
            [call.argv[0] for call in self.calls()],
            ["create-keychain", "set-keychain-settings", "unlock-keychain", "import", "set-key-partition-list", "find-identity", "delete-keychain"],
        )
        self.assertEqual(self.temporary_files(), [])

    def test_upload_without_its_secrets_is_skipped_with_a_notice(self):
        for missing in ["IOS_DISTRIBUTION_CERTIFICATE", "APP_STORE_CONNECT_KEY"]:
            with self.subTest(missing):
                result = self.upload(**{**self.secrets, missing: ""})
                notice = "::notice title=TestFlight::IOS_DISTRIBUTION_CERTIFICATE or APP_STORE_CONNECT_KEY is not set: the archive is not uploaded\n"
                self.assertEqual((result.returncode, result.stdout), (0, notice))
                self.assertEqual(self.calls(), [])
                self.assertFalse((self.tmp / "output").exists())


class TestFlightNotesTest(ScriptTest):
    API = "https://api.appstoreconnect.apple.com/v1"
    APPS = {"data": [{"id": "1605771084"}]}
    CREATED = {"data": {"id": "localization-1"}}

    def setUp(self):
        super().setUp()
        self.fake("curl", CURL)
        self.fake("sleep", "")
        self.key = self.tmp / "AuthKey.p8"
        openssl("genpkey", "-algorithm", "EC", "-pkeyopt", "ec_paramgen_curve:P-256", "-out", self.key)
        self.changes = ["Changes since 7.2-178:", f"- core: a change ({REPOSITORY}#8401)", f"All changes: https://github.com/{REPOSITORY}/compare/a...b"]

    def notes(self, *responses: dict | None, changes: list[str] | None = None, failing: int | None = None) -> subprocess.CompletedProcess:
        self.respond("curl", *responses)
        if failing:
            (self.tmp / f"responses/curl/{failing}.exit").write_text("22")
        return self.run_script(
            "testflight-notes.sh",
            "375",
            cwd=self.tmp,
            APP_STORE_CONNECT_KEY=self.key.read_text(),
            APP_STORE_CONNECT_KEY_ID="KEY1",
            APP_STORE_CONNECT_ISSUER_ID="issuer1",
            CHANGES="\n".join(changes or self.changes),
        )

    @staticmethod
    def builds(state: str | None) -> dict:
        return {"data": [] if state is None else [{"id": "build-375", "attributes": {"processingState": state}}]}

    def requests(self) -> list[list[str]]:
        return [["Authorization: Bearer <token>" if arg.startswith("Authorization: Bearer ") else arg for arg in call.argv] for call in self.calls("curl")]

    def request(self, *args: str) -> list[str]:
        return ["-sS", "-g", "--fail-with-body", "--max-time", "60", "-H", "Authorization: Bearer <token>", *args]

    def localization(self) -> dict:
        [post] = [call for call in self.calls("curl") if "POST" in call.argv]
        [body] = [arg for arg in post.argv if arg.startswith("@")]
        return json.loads(post.file(body))

    def reset(self) -> None:
        shutil.rmtree(self.tmp / "responses" / "curl", ignore_errors=True)
        shutil.rmtree(self.tmp / "calls")
        (self.tmp / "calls").mkdir()

    def test_what_to_test_is_set_after_the_build_is_processed(self):
        result = self.notes(self.APPS, self.builds(None), self.builds("PROCESSING"), self.builds("VALID"), self.CREATED)
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, "::notice title=TestFlight::What to Test of build 375 is set\n", ""))
        builds = self.request(f"{self.API}/builds?filter[app]=1605771084&filter[version]=375")
        [body] = [arg for arg in self.calls("curl")[-1].argv if arg.startswith("@")]
        post = self.request("-X", "POST", "-H", "Content-Type: application/json", "--data-binary", body, f"{self.API}/betaBuildLocalizations")
        self.assertEqual(self.requests(), [self.request(f"{self.API}/apps?filter[bundleId]=chat.simplex.app"), builds, builds, builds, post])
        self.assertEqual([call.argv for call in self.calls("sleep")], [["30"], ["30"]])
        localization = {
            "type": "betaBuildLocalizations",
            "attributes": {"locale": "en-US", "whatsNew": "\n".join(self.changes)},
            "relationships": {"build": {"data": {"type": "builds", "id": "build-375"}}},
        }
        self.assertEqual(self.localization(), {"data": localization})
        self.assertEqual(self.temporary_files(), [])

    def test_requests_carry_a_token_signed_with_the_app_store_connect_key(self):
        issued_after = int(time.time())
        self.notes(self.APPS, self.builds("VALID"), self.CREATED).check_returncode()
        issued_before = int(time.time())
        tokens = [arg.removeprefix("Authorization: Bearer ") for call in self.calls("curl") for arg in call.argv if arg.startswith("Authorization: ")]
        self.assertEqual(len(tokens), 3)
        header, claims, signature = tokens[0].split(".")
        self.assertEqual(json.loads(base64url(header)), {"alg": "ES256", "kid": "KEY1", "typ": "JWT"})
        issued = json.loads(base64url(claims))
        self.assertEqual(issued, {"iss": "issuer1", "iat": issued["iat"], "exp": issued["iat"] + 600, "aud": "appstoreconnect-v1"})
        self.assertTrue(issued_after <= issued["iat"] <= issued_before)
        self.assertEqual(len(base64url(signature)), 64)
        (self.tmp / "public.pem").write_bytes(openssl("pkey", "-in", self.key, "-pubout"))
        (self.tmp / "signature").write_bytes(der_signature(base64url(signature)))
        verified = openssl("dgst", "-sha256", "-verify", self.tmp / "public.pem", "-signature", self.tmp / "signature", stdin=f"{header}.{claims}".encode())
        self.assertEqual(verified, b"Verified OK\n")

    def test_what_to_test_is_cut_below_the_limit_of_app_store_connect(self):
        changes = ["Changes since 7.2-178:", *[f"- core: change {number:03} {'x' * 40}" for number in range(200, 0, -1)], self.changes[-1]]
        self.notes(self.APPS, self.builds("VALID"), self.CREATED, changes=changes).check_returncode()
        lines = self.localization()["data"]["attributes"]["whatsNew"].split("\n")
        self.assertLessEqual(len("\n".join(lines)), 3900)
        self.assertEqual(lines, changes[: len(lines) - 1] + changes[-1:])
        self.assertGreater(len("\n".join(changes[: len(lines)] + changes[-1:])), 3900)

    def test_token_is_signed_by_the_openssl_of_homebrew_when_present(self):
        homebrew = self.tmp / "homebrew/openssl@3"
        self.fake("brew", f"echo {homebrew}\n")
        self.fake("openssl@3", 'exec openssl "$@" < "$call/stdin"\n', homebrew / "bin/openssl")
        self.notes(self.APPS, self.builds("VALID"), self.CREATED).check_returncode()
        self.assertEqual([call.argv for call in self.calls("brew")], [["--prefix", "openssl@3"]])
        signed = [call.argv[:3] for call in self.calls("openssl@3") if call.argv[0] == "dgst"]
        self.assertEqual(signed, [["dgst", "-sha256", "-sign"]] * 3)
        self.assertEqual(self.localization()["data"]["attributes"]["whatsNew"], "\n".join(self.changes))

    def test_failures_leave_the_upload_with_a_warning(self):
        error = {"errors": [{"status": "409", "code": "ENTITY_ERROR.ATTRIBUTE.INVALID.DUPLICATE"}]}
        answered = f"App Store Connect answered: {json.dumps(error)}"
        warning = "::warning title=TestFlight::What to Test of build 375 is not set: {}\n"
        failures = [
            ("the app request fails", answered, [error], 1),
            ("the app is missing", "App Store Connect has no app chat.simplex.app", [{"data": []}], None),
            ("the build request fails", answered, [self.APPS, error], 2),
            ("the processing fails", "its processing state in App Store Connect is FAILED", [self.APPS, self.builds("FAILED")], None),
            ("the processing takes too long", "its processing state in App Store Connect is PROCESSING", [self.APPS, *[self.builds("PROCESSING")] * 60], None),
            ("the localization is refused", answered, [self.APPS, self.builds("VALID"), error], 3),
        ]
        for name, reason, responses, failing in failures:
            with self.subTest(name):
                self.reset()
                result = self.notes(*responses, failing=failing)
                self.assertEqual((result.returncode, result.stdout, result.stderr), (0, "", warning.format(reason)))
                self.assertEqual(len(self.calls("curl")), len(responses))
                self.assertEqual(self.temporary_files(), [])


class GooglePlayTest(ScriptTest):
    def setUp(self):
        super().setUp()
        self.fake("curl", CURL)
        self.fake("keytool", KEYTOOL, self.tmp / "jdk/bin/keytool")
        self.fake("jarsigner", JARSIGNER, self.tmp / "jdk/bin/jarsigner")
        self.bundle = self.tmp / "bundle/simplex.aab"
        self.bundle.parent.mkdir()
        self.bundle.write_text("bundle\n")
        self.key = self.tmp / "service-account.pem"
        openssl("genpkey", "-algorithm", "RSA", "-pkeyopt", "rsa_keygen_bits:2048", "-out", self.key)
        account = {"type": "service_account", "client_email": SERVICE_ACCOUNT_EMAIL, "private_key": self.key.read_text(), "token_uri": TOKEN_URI}
        self.secrets = {"GOOGLE_PLAY_SERVICE_ACCOUNT": json.dumps(account)}
        self.output = self.tmp / "output"
        self.summary = self.tmp / "summary.md"

    def google_play(self, **secrets: str) -> subprocess.CompletedProcess:
        return self.run_script(
            "google-play.sh",
            self.bundle,
            cwd=self.tmp,
            JAVA_HOME=str(self.tmp / "jdk"),
            GITHUB_OUTPUT=str(self.output),
            GITHUB_STEP_SUMMARY=str(self.summary),
            **secrets,
        )

    def share(self, *upload: dict | None) -> subprocess.CompletedProcess:
        self.respond("curl", {"access_token": "play token"}, *upload)
        return self.google_play(**self.secrets)

    def test_bundle_is_signed_with_a_key_of_the_run_and_shared(self):
        result = self.share(ARTIFACT)
        self.assertEqual(
            (result.returncode, result.stdout),
            (0, f"::add-mask::play token\n::notice title=Google Play::the bundle is shared for 60 days: {SHARING_URL}\n"),
        )
        calls = self.calls()
        self.assertEqual([call.name for call in calls], ["keytool", "jarsigner", "curl", "curl"])
        keytool, jarsigner, token, upload = calls
        keystore = keytool.argv[keytool.argv.index("-keystore") + 1]
        self.assertEqual(Path(keystore).parent.parent, self.tmp / "tmp")
        self.assertEqual(
            keytool.argv,
            [
                "-genkeypair", "-keystore", keystore, "-storepass:env", "KEYSTORE_PASSWORD",
                "-alias", "run", "-keyalg", "RSA", "-keysize", "2048", "-validity", "10000", "-dname", "CN=SimpleX Chat internal build",
            ],
        )
        self.assertEqual(jarsigner.argv, ["-keystore", keystore, "-storepass:env", "KEYSTORE_PASSWORD", str(self.bundle), "run"])
        self.assertEqual(jarsigner.file(keystore), b"keystore\n")
        self.assertRegex(keytool.env("KEYSTORE_PASSWORD"), r"\A[0-9a-f]{32}\Z")
        self.assertEqual(jarsigner.env("KEYSTORE_PASSWORD"), keytool.env("KEYSTORE_PASSWORD"))
        jwt = token.argv[-1].removeprefix("assertion=")
        self.assertEqual(
            token.argv,
            ["-sS", "--fail-with-body", TOKEN_URI, "--data-urlencode", "grant_type=urn:ietf:params:oauth:grant-type:jwt-bearer", "--data-urlencode", f"assertion={jwt}"],
        )
        self.assertEqual(
            upload.argv,
            [
                "-sS", "--fail-with-body", "-H", "Authorization: Bearer play token", "-X", "POST", "-H", "Content-Type: application/octet-stream",
                "--data-binary", f"@{self.bundle}", f"{SHARING}?uploadType=media",
            ],
        )
        self.assertEqual(upload.file(f"@{self.bundle}"), b"bundle\nsigned\n")
        self.assertEqual(self.output.read_text(), f"url={SHARING_URL}\n")
        self.assertEqual(self.summary.read_text(), f"### Google Play\n\nInternal app sharing, valid for 60 days: {SHARING_URL}\n")
        self.assertEqual(self.temporary_files(), [])

    def test_upload_without_a_link_fails(self):
        result = self.share({"certificateFingerprint": "4F:0B:22"})
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(result.stdout, "::add-mask::play token\n")
        self.assertFalse(self.output.exists())
        self.assertEqual(self.temporary_files(), [])

    def refused(self, request: int, refusal: dict) -> subprocess.CompletedProcess:
        responses = [{"access_token": "play token"}, ARTIFACT]
        responses[request - 1] = refusal
        self.respond("curl", *responses)
        (self.tmp / f"responses/curl/{request}.exit").write_text("22")
        return self.google_play(**self.secrets)

    def test_refused_token_request_prints_the_reply_of_google(self):
        refusal = {"error": "invalid_grant", "error_description": "Invalid JWT Signature."}
        result = self.refused(1, refusal)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(result.stdout, "")
        self.assertIn(f"::error title=Google Play::{json.dumps(refusal)}\n", result.stderr)
        self.assertEqual(len(self.calls("curl")), 1)
        self.assertFalse(self.output.exists())
        self.assertEqual(self.temporary_files(), [])

    def test_refused_upload_prints_the_reply_of_google(self):
        refusal = {"error": {"code": 400, "message": "Request contains an invalid argument.", "status": "INVALID_ARGUMENT"}}
        result = self.refused(2, refusal)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(result.stdout, "::add-mask::play token\n")
        self.assertIn(f"::error title=Google Play::{json.dumps(refusal)}\n", result.stderr)
        self.assertFalse(self.output.exists())
        self.assertEqual(self.temporary_files(), [])

    def test_token_is_requested_with_a_jwt_signed_by_the_service_account(self):
        issued_after = int(time.time())
        self.share(ARTIFACT).check_returncode()
        issued_before = int(time.time())
        header, claims, signature = self.calls("curl")[0].argv[-1].removeprefix("assertion=").split(".")
        for part in [header, claims, signature]:
            self.assertRegex(part, r"\A[A-Za-z0-9_-]+\Z")
        self.assertEqual(json.loads(base64url(header)), {"alg": "RS256", "typ": "JWT"})
        issued = json.loads(base64url(claims))
        self.assertEqual(
            issued,
            {
                "iss": SERVICE_ACCOUNT_EMAIL,
                "scope": "https://www.googleapis.com/auth/androidpublisher",
                "aud": TOKEN_URI,
                "iat": issued["iat"],
                "exp": issued["iat"] + 600,
            },
        )
        self.assertTrue(issued_after <= issued["iat"] <= issued_before)
        (self.tmp / "public.pem").write_bytes(openssl("pkey", "-in", self.key, "-pubout"))
        (self.tmp / "signature").write_bytes(base64url(signature))
        verified = openssl(
            "dgst", "-sha256", "-verify", self.tmp / "public.pem", "-signature", self.tmp / "signature",
            stdin=f"{header}.{claims}".encode(),
        )
        self.assertEqual(verified, b"Verified OK\n")

    def test_sharing_without_its_secret_is_skipped_with_a_notice(self):
        result = self.google_play(GOOGLE_PLAY_SERVICE_ACCOUNT="")
        notice = "::notice title=Google Play::GOOGLE_PLAY_SERVICE_ACCOUNT is not set: the bundle is not shared\n"
        self.assertEqual((result.returncode, result.stdout), (0, notice))
        self.assertEqual(self.calls(), [])
        self.assertFalse(self.output.exists())


class MacosScriptsTest(unittest.TestCase):
    def test_scripts_of_macos_runners_need_no_more_than_bash_3_2(self):
        scripts = macos_scripts()
        known = {
            "scripts/ci/internal-release/approved-run.sh",
            "scripts/ci/internal-release/build-core.sh",
            "scripts/ci/internal-release/testflight.sh",
            "scripts/ci/internal-release/testflight-notes.sh",
            "scripts/ci/internal-release/ios-archive.sh",
            "scripts/ci/internal-release/build-numbers.sh",
            "scripts/ci/internal-release/build-macos-dmg.sh",
            "scripts/ci/build-desktop-mac.sh",
            "scripts/ci/ios-sim/ui",
        }
        self.assertEqual(known - scripts, set())
        problems = [
            f"{script}:{number}: {feature}"
            for script in sorted(scripts)
            for number, line in enumerate((ROOT / script).read_text().splitlines(), 1)
            for feature, pattern in BASH_3_2_MISSING.items()
            if re.search(pattern, line)
        ]
        self.assertEqual(problems, [])


if __name__ == "__main__":
    unittest.main()

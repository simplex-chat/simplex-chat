# docs: docs are wrong or outdated

Documentation changes, and hash checks in the CLI install script. Master: 7f28c9fc5b (2026-11-28). One PR from `nd/docs-fixes`. fork #N is Narasimha-sc/simplex-chat#N.

## Issues

| Issue | Decision |
|---|---|
| #7714 | fix |
| fork #28 | merge into this PR, docs files only |
| #6774 | fix |
| #6772 | fix |
| #5081 | merge the remaining part into this PR |
| #5801 | fix |
| #638 | fix: hash checks of the script and the binary |
| #971 | out: heading kept |
| #1337 | fix, docs only |
| simplexmq#393 | close: fixed by #4355 |
| #6636 | out: needs a simplexmq code change; the docs match the program today |
| #2985 | out: build docs will change |
| #6667, #2714, #6400, #5563, #6529, #4746 | out: website code |
| #5642 | out: kept open for the translation scheme |
| #6439, #5098, #4806, #3783, #4309, #4841, #1338, #6563, #5818, #3591 | out: policy, product or feature work |

## Changes

### Server docs

- `docs/SERVER.md:444` and `:498`: both links point to `scripts/docker/docker-compose-smp.env` on simplexmq stable (`docker-compose-smp-complete.env` and `docker-compose-smp-manual.env` return 404).
- `docs/SERVER.md`, manual setup, step 3: states that Docker Compose uses the default 1 from `${WEB_MANUAL:-1}` when `.env` leaves `WEB_MANUAL` unset.
- `docs/XFTP-SERVER.md:171`: the `docker-compose-xftp.env` link points to that file instead of `docker-compose-xftp.yml`.

### Group and directory docs

- `docs/DIRECTORY.md`, "How to add a group":
  - links `guide/secret-groups.md` for creating a group;
  - states: connect to the directory service by its address, from the owner profile, selected under "Your profile" instead of "Incognito";
  - states: a contact connected incognito is not invited; delete it and connect again;
  - states: a group created with Incognito on, or joined incognito, cannot be added.
- `docs/guide/secret-groups.md`:
  - the new group button on Android, desktop and iOS, with the "Reachable" toolbar settings;
  - joining completes while the inviter's or link owner's app is running and connected;
  - "Review members" set to "all" adds approval of link joins by a moderator, admin or owner;
  - a group listed in SimpleX Directory: link joins connect while the owner is offline, and wait for approval when review is "all"; the listing makes the group public.
- Old group and team addresses: replaced with the addresses of `README.md`, from the `docs/` and `README` files of fork #28. In `docs/lang/cs`, `fr` and `pl/README.md`, fork #28 also brings the sections that follow the English `README.md`: team contact, directory and #simplex-devs.
- `README.md:51` and `docs/ABOUT.md:14`: name the "Ask SimpleX Team" contact.

### Data docs

- `docs/guide/managing-data.md:35-38`, which `docs/guide/chat-profiles.md:97` links: the desktop passphrase is plaintext (base64 text), in `settings.properties`:
  - Linux, macOS: `$XDG_CONFIG_HOME/simplex/`, default `~/.config/simplex/`
  - Windows: `%AppData%\SimpleX\`

### CLI install script

Hash checks cover transport integrity; the hashes come from the GitHub API.

- `install.sh`:
  - the expected SHA-256 hash of the asset is read from the `digest` field of `GET /repos/simplex-chat/simplex-chat/releases/{latest | tags/<tag>}`;
  - the binary is downloaded to `$BIN_PATH.download` and replaces `$BIN_PATH` only when its hash matches;
  - a release without a hash for the asset, a mismatch or a missing `sha256sum` and `shasum` stops the installation.
- `README.md` and `docs/CLI.md`: a command block checks the Git blob SHA-1 of the downloaded `install.sh` against the `sha` of `GET /repos/simplex-chat/simplex-chat/contents/install.sh?ref=stable`, then runs it.

```mermaid
sequenceDiagram
  participant U as User shell
  participant A as GitHub API
  participant R as GitHub raw / releases
  U->>R: download install.sh
  U->>A: contents install.sh sha
  U->>U: compare blob SHA-1, run install.sh on match
  U->>A: release JSON, asset digest
  U->>R: download binary
  U->>U: compare SHA-256, install on match
```

### Wording

- `README.md:51` and `docs/lang/pl/README.md:45`: the "chat with the developers" button, absent from the apps, is removed from the text.
- `docs/lang/cs/README.md`: every contents link points to its Czech heading; the EN link points to `/README.md`; the OpenCollective link gets its missing `[`.
- `docs/SIMPLEX.md:74`: "If operator's servers" becomes "If the operator's servers".

## Steps

```mermaid
sequenceDiagram
  participant A as Agent
  participant F as Fork branch
  participant U as Upstream
  participant M as Maintainer
  A->>F: commit plan, push nd/docs-fixes
  A->>U: open draft PR (plan review point)
  M->>A: plan approved
  A->>F: take the docs files of fork #28 and #5081
  A->>F: commit changes by section
  A->>F: check links (curl)
  A->>U: mark ready after review rounds pass
  M->>U: review and merge
  A->>U: close simplexmq#393, fork #28, #5081 with links
```

## Checks

- Every changed link returns 200 (`curl -sI`).
- The changed Markdown renders on GitHub.

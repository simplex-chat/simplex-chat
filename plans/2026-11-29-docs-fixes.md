# docs: docs are wrong or outdated

Documentation changes only. Master: 7f28c9fc5b (2026-11-28). One PR from `nd/docs-fixes`. fork #N is Narasimha-sc/simplex-chat#N.

## Issues

| Issue | Decision |
|---|---|
| #7714 | fix |
| fork #28 | merge into this PR, docs files only |
| #6774 | fix |
| #6772 | fix |
| #5081 | merge the remaining part into this PR |
| #5801 | fix |
| #638 | fix, docs only |
| #971 | fix |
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
- `docs/SERVER.md`, manual setup, step 3: states that `docker-compose.yml` sets `WEB_MANUAL` to 1 when `.env` leaves it unset (`${WEB_MANUAL:-1}`, line 485).

### Group and directory docs

- `docs/DIRECTORY.md`, "How to add a group":
  - links the directory address from line 15;
  - states: connect to the directory as a contact, then invite it to the group as `admin`;
  - states: a group created incognito cannot invite contacts;
  - links `guide/secret-groups.md` for creating a group.
- `docs/guide/secret-groups.md:16`: names the new group button on desktop as well as on mobile.
- `docs/guide/secret-groups.md`: states that joining by a link needs the link owner, and joining by an invitation needs the inviter, to be online.
- Old group and team addresses in the docs and translated readmes: replaced with the addresses of `README.md` (fork #28, its `docs/` and `README` files only).

### Data docs

- `docs/guide/managing-data.md:35-38`, which `docs/guide/chat-profiles.md:97` links: the desktop passphrase file is `settings.properties`:
  - Linux, macOS: `$XDG_CONFIG_HOME/simplex/`, default `~/.config/simplex/`
  - Windows: `%AppData%\SimpleX\`

### CLI install docs

- `README.md` and `docs/CLI.md`: the pipe-to-bash line states that `bash` runs the script unseen, and a download-read-run alternative follows it.
- `docs/BUSINESS.md` and `docs/CHAT-RELAY.md`: link the alternative in `docs/CLI.md`.

### Wording

- `docs/SIMPLEX.md:61`: heading "Comparison with other protocols" becomes "Selected properties compared with other protocols".
- `README.md:51` and `docs/lang/pl/README.md:45`: the "chat with the developers" button, absent from the apps, is removed from the text.
- `docs/lang/cs/README.md`: every contents link points to its Czech heading.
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

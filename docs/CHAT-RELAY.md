---
title: Hosting your own Chat Relay
revision: 28.07.2026
templateEngineOverride: md
---

# Hosting your own Chat Relay

Chat relays are used to deliver channel messages in SimpleX Network. Read more about channels in this [whitepaper](https://github.com/simplex-chat/simplex-chat/blob/master/docs/protocol/channels-overview.md) and this [blog post](https://simplex.chat/blog/20260430-simplex-channels-v6-5-consortium-crowdfunding-freedom-of-speech.html).

A chat relay is the SimpleX Chat CLI (`simplex-chat`) running in relay mode (`--relay`). It has its own profile (a display name and a picture), its own address, and in addition to delivering messages, it can generate data for web previews of the channels it delivers.

This guide explains how to set up a chat relay on a Linux server, how to run it, and (optionally) how to configure [Caddy](https://caddyserver.com) to serve data for channel web previews.

> **Please note**: This guide applies only to SimpleX Chat v7.0.0-beta.4 and later.

## Table of Contents

- [Install the CLI](#install-the-cli)
- [Run the relay](#run-the-relay)
   - [Relay options](#relay-options)
   - [Get the relay address](#get-the-relay-address)
   - [Run relay commands](#run-relay-commands)
   - [Operators' group](#operators-group)
   - [Reports](#reports)
   - [Commands](#commands)
- [Run with Docker](#run-with-docker)
- [Channel web previews](#channel-web-previews)
   - [Relay web options](#relay-web-options)
   - [Serve the previews with Caddy](#serve-the-previews-with-caddy)
   - [Reload CORS automatically](#reload-cors-automatically)
   - [Verify](#verify)

## Install the CLI

The relay is the standard `simplex-chat` CLI binary. Install or update it with the install script:

```sh
curl -o- https://raw.githubusercontent.com/simplex-chat/simplex-chat/stable/install.sh | bash
```

Other options (manual binary download, building from source) are in the [CLI guide](./CLI.md#download-chat-client).

Copy the installed `simplex-chat` binary to `/usr/local/bin/simplex-chat-relay`. The guide uses that name so the relay is separate from any interactive `simplex-chat` you also run on the server.

Create a dedicated user for the relay (called `relay` below), so it does not run as root and keeps its database in one place:

```sh
sudo useradd -m relay
```

The `useradd -m` flag creates its home directory `/home/relay`, where the guide keeps the database and picture. Run the relay commands (the `-e` commands below) as this user, for example with `sudo -u relay ...`; run the `systemd` and Caddy steps as root.

## Run the relay

Run the relay as a `systemd` service. With `--headless` and `--yes-migrate` it starts without any interactive prompts. It creates its profile and address on the first start, and writes its output to the journal.

Create a run script `/usr/local/bin/relay-run`:

```sh
#!/bin/sh
exec /usr/local/bin/simplex-chat-relay \
  --relay \
  --headless \
  --yes-migrate \
  --user-display-name "My Relay" \
  --user-image-file /home/relay/avatar.png \
  -d /home/relay/relay
```

```sh
chmod +x /usr/local/bin/relay-run
```

Create `/etc/systemd/system/simplex-relay.service`:

```ini
[Unit]
Description=SimpleX Chat relay
After=network.target

[Service]
User=relay
ExecStart=/usr/local/bin/relay-run
Restart=always
StandardInput=null

[Install]
WantedBy=multi-user.target
```

Enable and start it:

```sh
systemctl daemon-reload
systemctl enable --now simplex-relay
```

The first start creates the relay profile (with the given name and picture) and its address; later starts reuse them. Both are written to the journal:

```
Current user: My Relay
Chat relay address is created:
https://smp4.simplex.im/r#73iEnnvCqPTVGArCAWUcRaj5hxRb7TbPCSZ2JY2VjCQ
```

### Relay options

| Option | Purpose |
| --- | --- |
| `--relay` | Run as a chat relay. Required. |
| `--headless` | Don't ask interactive questions; create the profile and address automatically. On first start it also needs `--user-display-name`. |
| `--yes-migrate` | Apply the database migrations of a new version at start without asking. Under systemd or Docker, no console is available for the question. |
| `--user-display-name NAME` | The relay's display name. Creates the profile on first start; on later starts it must match the existing profile. |
| `--user-image-file FILE` | The relay's picture, from a `.png`, `.jpg` or `.jpeg` file, cropped to a square and resized to the profile image limit. Applied **only when the profile is created**; ignored afterwards. |
| `--relay-address-server SERVER` | Create the relay address on a specific SMP server, e.g. `smp://<fingerprint>@smp.example.com`. By default a preset server is used. Requires `--relay`. |
| `--own-server-domains DOMAINS` | Comma-separated domains of the servers you trust, e.g. `simplex.im,example.com`, subdomains included. When a channel link on these servers is deleted or blocked, the relay stops delivering the channel's messages. It checks the link of each channel it serves, `--relay-checks-concurrency` at once, 5 minutes after it starts and 5 minutes after each previous check, and resumes delivery when the link lists the relay again; one day after the link is deleted, it deletes its connections of the channel and stops checking the link. Without this option, the relay prints a warning at start and keeps delivering. |
| `--relay-checks-concurrency COUNT` | Channel links the relay reads at once when it checks them, 8 by default. |
| `--relay-operators-group-create` | Create the [operators' group](#operators-group) and print its link for the first owner. Requires `--relay`. |
| `--relay-operators-group-join LINK` | Join an operators' group via a group link; an owner accepts the relay as a member. Requires `--relay`. |
| `--relay-operators-group-delete` | Leave the operators' group and delete it on the relay. Requires `--relay`. |

### Get the relay address

The address is created and logged on the first start. Read it from the journal at any time:

```sh
journalctl -u simplex-relay | grep -A1 "address is created"
```

### Run relay commands

The service runs headless, so there is no attached terminal to type into. To run a one-off command, stop the service, run the command against the relay's database with `-e`, then start it again. For example, to change the picture (`--user-image-file` only sets it when the profile is first created):

```sh
systemctl stop simplex-relay
simplex-chat-relay -d /home/relay/relay -e "/set profile image file /home/relay/new-avatar.png"
systemctl start simplex-relay
```

### Operators' group

A relay has at most one operators' group, named `Relay operators`.
Create the group on one relay, then join it from your other relays.

To create the group, stop the service and run the relay with `--relay-operators-group-create`:

```sh
systemctl stop simplex-relay
sudo -u relay simplex-chat-relay --relay --headless -d /home/relay/relay --relay-operators-group-create
```

The relay prints the group link:

```
Operators' group link, for the first owner: https://smp4.simplex.im/g#...
```

Join the group via this link in the SimpleX Chat app: the first person who joins becomes an owner.
Later members who join via this link wait for the owners' review; the link stays.
Then stop the relay with Ctrl+C and start the service again.
Owners invite the team from the app.

To add another relay, an owner creates a group link in the app, and that relay runs once with this link:

```sh
systemctl stop simplex-relay
sudo -u relay simplex-chat-relay --relay --headless -d /home/relay/relay --relay-operators-group-join "https://smp4.simplex.im/g#..."
```

The relay prints `Joining the operators' group` and joins as a member;
it completes joining after the service starts again and an owner accepts it in the app.

With `--relay-operators-group-delete`, the relay leaves its operators' group, deletes it,
and prints `Operators' group deleted`.
The group stays for its other members.

A relay with an operators' group prints `the relay has an operators' group` for `--relay-operators-group-create`
and `--relay-operators-group-join`; to switch groups, run it with `--relay-operators-group-delete`,
then with `--relay-operators-group-join`.
A relay that was removed from its operators' group, or whose operators' group was deleted,
can create or join another one.

### Reports

Subscribers can report a channel to its relays, with a reason and an optional text.
The relay accepts one report from a subscriber of a channel in 12 hours.
It records each report as a message in its notes chat, and writes one line to the journal:

```
Report: News Daily https://smp4.simplex.im/c#... spam: ‹text› from alice https://smp4.simplex.im/a#...
```

A relay with an operators' group also posts the report to this group.
The message has the channel's name, full name, short description, welcome message and link, the reason and the text,
the reporter's name, full name and address, and the command `/suspend` with the channel link.
In this message and in the notes chat, a command in these fields is replaced with `<user command removed>`.
The relays of a channel post a report in turn, 10 seconds apart:
a relay does not post a report of the same channel, reporter and reason that its operators' group already has.

### Commands

Owners and admins of the operators' group give commands to the relays as messages in the group.
Each relay of the group that serves the channel runs the command and replies in the group.
A relay runs a message only when the whole message is one command.
‹link› is the channel link, in either of its forms.

| Command | The relay |
|---|---|
| `/suspend ‹link›` | suspends the delivery of the channel's messages and sends a notice to the channel's owners |
| `/resume ‹link›` | resumes the delivery and sends a notice to the channel's owners |
| `/leave ‹link›` | leaves the channel and refuses its later invitations |
| `/allow ‹link›` | accepts the channel's later invitations |
| `/delete ‹link›` | deletes the channel after the relay has left it; only owners of the operators' group give this command |
| `/notice ‹link› ‹text›` | sends the text to the channel's owners |

While the delivery is suspended, the relay stores the messages of the channel and does not deliver them,
also after `/resume`, except the owners' deletions, the deletion of the channel and the relay's removal from it;
a message of a member's chat with admins received while the delivery is suspended is delivered
when its sender edits it after `/resume`.
The posts received while the delivery is suspended stay undelivered, also after `/resume`:
the relay delivers no edit or deletion of them, and the history after `/resume` and the web page of the channel
leave them out.
While the delivery is suspended, new subscribers join without the history.

## Run with Docker

The relay can also be built and run with Docker Compose, using PostgreSQL for storage. The files are in [`scripts/relay`](https://github.com/simplex-chat/simplex-chat/tree/master/scripts/relay).

1. Clone the repository and switch to the relay directory:

   ```sh
   git clone https://github.com/simplex-chat/simplex-chat
   cd simplex-chat/scripts/relay
   ```

2. Copy the example environment file, then set `RELAY_NAME`, `RELAY_WEB_DOMAIN` and `POSTGRES_PASSWORD` in it,
   and `RELAY_OWN_SERVER_DOMAINS` for the option `--own-server-domains`:

   ```sh
   cp .env.example .env
   ```

3. Create the directory for the previews and the CORS file, owned by the container's user (UID `1000`):

   ```sh
   mkdir -p /var/www/relay-web-channels/channel
   chown -R 1000:1000 /var/www/relay-web-channels
   chmod 0755 /var/www/relay-web-channels
   ```

4. Create the output directory for the relay address, then build and start:

   ```sh
   mkdir -p out && chown 1000:1000 out
   docker compose build
   docker compose up -d
   ```

   The first build compiles from source and takes a while.

5. Read the relay address, written on the first start:

   ```sh
   cat out/relay-address.txt
   ```

To update the relay, pull the repository, then build and start again:

```sh
git pull
docker compose build
docker compose up -d
```

Make local changes in `docker-compose.override.yml`, not in the files of the repository, so that `git pull` succeeds.
The image is built from the commit set by `CHAT_REF` in the `Dockerfile`;
`docker compose build --build-arg CHAT_REF=<ref>` builds another tag, branch or commit
that can be built with the Dockerfile's GHC 9.14.2: master can, stable cannot.

To give the relay a picture, put a small `.png`/`.jpg`/`.jpeg` file (large images are rejected) next to the compose file and add a `docker-compose.override.yml`:

```yaml
services:
  relay:
    environment:
      RELAY_IMAGE_FILE: /avatar.png
    volumes:
      - ./avatar.png:/avatar.png:ro
```

To run a one-off command against the relay's database, override the entrypoint:

```sh
docker compose run --rm --entrypoint sh relay -c \
  'simplex-chat-relay -d "$DB_CONN" -e "/set profile image file /avatar.png"'
```

Relay metrics from the database are published by [sql_exporter](https://github.com/burningalchemist/sql_exporter) on `127.0.0.1:9399/metrics`, with the queries in `sql_exporter.yml`.

Relay database live in PostgreSQL docker volume. To print the full path to PostgreSQL database, execute in the host:

```sh
docker volume inspect simplex-chat-relay_pgdata --format '{{.Mountpoint}}'
```

## Channel web previews

Chat relays can render recent messages of its public channels as JSON files, which can be served over HTTPS using a web server to create channel web previews. This is optional.

### Relay web options

Add these to the run script (`--relay-web-domain` and `--relay-web-dir` must be given together):

```sh
  --relay-web-domain relay.example.com \
  --relay-web-dir /var/www/relay-web-channels/channel \
  --relay-web-cors-file /var/www/relay-web-channels/cors.conf \
  --relay-web-interval 30 \
```

| Option | Purpose |
| --- | --- |
| `--relay-web-domain DOMAIN` | Domain the previews are served from. |
| `--relay-web-dir DIR` | Directory the relay writes channel JSON files to. |
| `--relay-web-cors-file FILE` | File the relay writes the generated Caddy CORS config to. |
| `--relay-web-interval SECONDS` | How often previews are regenerated (default `300`). |
| `--relay-web-item-count COUNT` | Recent messages per channel preview (default `50`). |

Create the web directory, owned by the relay user:

```sh
mkdir -p /var/www/relay-web-channels/channel
chmod 0755 /var/www/relay-web-channels
chown -R relay:relay /var/www/relay-web-channels
```

Restart the relay so the new flags take effect:

```sh
systemctl restart simplex-relay
```

### Serve the previews with Caddy

This section uses [Caddy](https://caddyserver.com) as the web server. Install it (Debian/Ubuntu):

```sh
sudo apt install -y debian-keyring debian-archive-keyring apt-transport-https curl &&\
curl -1sLf 'https://dl.cloudsmith.io/public/caddy/stable/gpg.key' | sudo gpg --dearmor -o /usr/share/keyrings/caddy-stable-archive-keyring.gpg &&\
curl -1sLf 'https://dl.cloudsmith.io/public/caddy/stable/debian.deb.txt' | sudo tee /etc/apt/sources.list.d/caddy-stable.list &&\
sudo apt update && sudo apt install caddy
```

The relay writes files to `/var/www/relay-web-channels/channel/<id>.json`. Serve them, and import the relay's generated CORS rules, in your `Caddyfile`:

```
relay.example.com {
  encode zstd gzip

  handle /channel/* {
    root * /var/www/relay-web-channels    # files resolve to .../channel/<id>.json
    file_server
    import /etc/caddy/simplex-cors.conf
  }
}
```

Keep `root` at the parent directory with a non-stripping `handle`. That is what makes `/channel/<id>.json` resolve to `.../channel/<id>.json`. Do not point `root` at the `channel` subdirectory: the relay's generated CORS matchers are `/channel/*.json`, which only match when the prefix is kept.

```sh
touch /etc/caddy/simplex-cors.conf      # so the import doesn't fail before the first write
usermod -aG relay caddy                 # let caddy read the relay user's files
systemctl restart caddy                 # restart (not reload) to pick up the group
```

### Reload CORS automatically

The relay updates its CORS file as channels change. Copy it into Caddy's config and reload Caddy whenever it changes.

Create `/usr/local/bin/simplex-cors-sync.sh`:

```sh
#!/bin/sh
set -eu
SRC=/var/www/relay-web-channels/cors.conf
DST=/etc/caddy/simplex-cors.conf
[ -f "$SRC" ] || exit 0
cmp -s "$SRC" "$DST" 2>/dev/null && exit 0
install -m 0644 "$SRC" "$DST"
systemctl reload caddy
logger -t simplex-cors "reloaded caddy"
```

Create `/etc/systemd/system/simplex-cors-sync.service`:

```ini
[Unit]
Description=Sync SimpleX relay CORS config to Caddy
StartLimitIntervalSec=0
[Service]
Type=oneshot
ExecStart=/usr/local/bin/simplex-cors-sync.sh
```

Create `/etc/systemd/system/simplex-cors-sync.path` to run the service whenever the relay's CORS file changes:

```ini
[Unit]
Description=Watch SimpleX relay CORS config
After=caddy.service
[Path]
PathChanged=/var/www/relay-web-channels/cors.conf
Unit=simplex-cors-sync.service
TriggerLimitIntervalSec=0
[Install]
WantedBy=multi-user.target
```

Enable it:

```sh
chmod +x /usr/local/bin/simplex-cors-sync.sh
systemctl daemon-reload
systemctl enable --now simplex-cors-sync.path
```

### Verify

```sh
systemctl status simplex-cors-sync.path              # active (waiting)
ls /var/www/relay-web-channels/channel               # a JSON file appears once a public channel renders
curl -sI https://relay.example.com/channel/<id>.json | grep -i access-control
```

The `curl` should return `access-control-*` headers, and the channel link should open a web preview in a browser.

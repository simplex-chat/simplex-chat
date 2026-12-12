# SimpleX Release Bot

The bot announces each release of [simplex-chat-test](https://github.com/simplex-chat/simplex-chat-test/releases), the internal builds approved for testing, in a public SimpleX channel. Anyone joins the channel by its link; only the bot posts.

A post contains the release tag with its page, the release notes as the release workflow wrote them (versions, the TestFlight build, the changes and the Google Play link), and the download links of each platform.

## How it works

- At the first start the bot creates the channel on up to 3 enabled chat relays of its servers (the preset SimpleX Chat relays), with the profile from the config. Each later start applies the config to the channel profile. At each start the bot logs the channel's link once a relay of the channel is active.
- Every `poll_minutes` the bot reads the newest 10 releases from GitHub's public API, without a token: 12 of the 60 requests per hour that GitHub allows each IP address without a token. On a rate limit, it waits until the limit resets.
- The bot posts the releases newer than the last posted one, oldest first, as the channel. At the first start it posts only the newest release. It posts only while a relay of the channel is active, as a post reaches the subscribers only through an active relay; otherwise the releases wait for the next poll.
- After each post, the id of the posted release is stored in the channel's custom data in the bot's database, so that a restart continues after it. A stop between a post and this write repeats that post once. A release whose post failed is posted at the next poll.

The bot reads only public data, so the release workflow holds no SimpleX keys.

## Configuration

`--config <path>` names the TOML file, `config.toml` by default. [config.toml.example](config.toml.example) has every key.

| Key | Value |
|---|---|
| `bot.name` | display name of the bot's profile |
| `bot.db_prefix` | SQLite path prefix: `<prefix>_chat.db` and `<prefix>_agent.db` |
| `bot.repository` | the GitHub repository of the releases, `simplex-chat/simplex-chat-test` |
| `bot.poll_minutes` | minutes between two requests to GitHub |
| `channel.name` | channel name |
| `channel.short_description` | short description of the channel |
| `channel.welcome` | welcome message, shown to each subscriber who joins |
| `channel.comments` | `true` lets subscribers comment under the posts |
| `channel.downloads` | `"all"`: links to the packages of every platform; `"android"`: links to the APKs only |

Changes of `channel.*` apply to the channel at the next start.

## Deployment with Docker

The bot runs as one long-lived Docker Compose service, as the support bot does (scripts/support-bot), on the server of the directory and support bots. The image contains the libsimplex and Node.js add-on that the pinned `simplex-chat` package names, downloaded and checked by SHA-256 when the image is built.

From `apps/simplex-release-bot`:

```sh
cp config.toml.example config.toml
docker compose up --build -d
docker compose logs release-bot | grep "Channel link"
```

`config.toml` is mounted at `/etc/release-bot/config.toml`, and the database is in the named volume `release-bot-data`, at `/data`.

The database holds the keys of the channel and of its connections to the relays. It is used by one process at a time, and it is never replaced by an older copy, such as a restored backup: the chat protocol keeps the state of each connection in it, and an older state breaks the connections. When the volume is lost, the bot creates a new channel at its next start, and the new link has to be published again.

A newer image is deployed with `docker compose up --build -d`; the database is migrated at the start.

## Development

```sh
npm ci
npm run build
npm test
```

The tests replace the chat API with a mock and GitHub with recorded responses in [test/fixtures](test/fixtures). CI runs them, builds the image and opens a database with its libsimplex: [CI guide, release-bot](../../scripts/ci/README.md#release-bot).

`node dist/index.js --config config.toml` runs the bot without Docker; it downloads libsimplex and the add-on at the first start unless `SIMPLEX_LIBS_DIR` and `SIMPLEX_ADDON_PATH` name local copies.

# Store service deployment

- `compose.yml`: the service, built from `Dockerfile`, with `./config` mounted read-only, and the
  webapps service, which copies both built sites into `./webapps/badges` and `./webapps/names` for
  Caddy with rsync and exits.
- `compose.dev.yml`: adds a local chain and database to `compose.yml`, for development.
- `Dockerfile`, `Dockerfile.dockerignore`: the image, built from the repository root. Its names site
  says on every screen that the page has moved to simplex.domains (`VITE_MOVED_TO`).
- `store_service.ini.example`: the template of `config/store_service.ini`.
- `dev/chain.sh`: the dev chain, which also writes the dev `config/store_service.ini`.
- `dev/contract-run.sh`: runs the names webapp's end-to-end cases against the service.
- `config/`, `webapps/`, `data/`, `.env`: local state, gitignored.

Production, with PostgreSQL at `BADGE_DB_CONN` (by default
`postgresql://simplex@127.0.0.1:5432/badge_service`), and the ini filled in before the last command:

```
git submodule update --init ../../apps/simplex-domains ../../src/Simplex/Chat/LinkPreview/certifi
install -d -m 700 config
install -d webapps
install -m 600 store_service.ini.example config/store_service.ini
docker compose up -d --build
```

Development, from a fresh clone:

```
git clone https://github.com/simplex-chat/simplex-chat && cd simplex-chat
git submodule update --init apps/simplex-domains src/Simplex/Chat/LinkPreview/certifi
cd scripts/store-service
printf '%s\n' COMPOSE_FILE=compose.yml:compose.dev.yml BADGE_DB_CONN=postgresql://simplex@127.0.0.1:5433/store_service > .env
install -d webapps
docker compose up -d --build
```

The names site is then on `http://127.0.0.1:8081`, the badges site on `http://127.0.0.1:8080`.

Everything else is in [apps/simplex-store-service/README.md](../../apps/simplex-store-service/README.md#deployment).

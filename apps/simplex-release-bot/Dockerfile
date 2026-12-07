# syntax=docker/dockerfile:1

ARG NODE=24

FROM node:${NODE}-bookworm-slim AS build

WORKDIR /app
COPY package.json package-lock.json ./
RUN npm ci --no-audit --no-fund && \
    XDG_CACHE_HOME=/tmp/cache npx simplex-chat install --backend sqlite && \
    cp -r "$(dirname "$(find /tmp/cache -name libsimplex.so)")" /opt/libs && \
    cp "$(find /tmp/cache -name '*.node')" /opt/simplex.node

COPY tsconfig.json ./
COPY src ./src
RUN npm run build && npm prune --omit=dev

FROM node:${NODE}-bookworm-slim

ENV DEBIAN_FRONTEND=noninteractive

RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates dumb-init libffi8 libgmp10 libnuma1 libssl3 zlib1g && \
    rm -rf /var/lib/apt/lists/*

RUN mkdir -p /data && chown node:node /data && chmod 0700 /data

COPY --from=build /opt/libs /opt/simplex/libs
COPY --from=build /opt/simplex.node /opt/simplex/simplex.node
COPY --from=build --chown=node:node /app/package.json /app/
COPY --from=build --chown=node:node /app/node_modules /app/node_modules
COPY --from=build --chown=node:node /app/dist /app/dist
ENV SIMPLEX_LIBS_DIR=/opt/simplex/libs \
    SIMPLEX_ADDON_PATH=/opt/simplex/simplex.node \
    NODE_ENV=production

USER node
WORKDIR /app

ENTRYPOINT ["dumb-init", "--", "node", "dist/index.js"]
CMD ["--config", "/etc/release-bot/config.toml"]

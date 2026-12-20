#!/bin/bash

set -euo pipefail

out=$1
curl --proto '=https' --tlsv1.2 -sSf -o "$RUNNER_TEMP/install" https://releases.nixos.org/nix/nix-2.35.6/install
echo "6f7bf206efb54cd4941fb274930dbc74fdfc16fcb06757ef261c8d7d69cfd60e  $RUNNER_TEMP/install" | shasum -a 256 -c
cat > "$RUNNER_TEMP/nix.conf" << EOF
experimental-features = nix-command flakes
max-jobs = auto
cores = 0
substituters = https://cache.nixos.org https://cache.zw3rk.com https://cache.iog.io
trusted-public-keys = cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY= loony-tools:pr9m4BkM/5/eSTZlkQyRt57Jz7OMBxNSUiMC4FkcNfk= hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ=
EOF
sh "$RUNNER_TEMP/install" --daemon --yes --no-channel-add --nix-extra-conf-file "$RUNNER_TEMP/nix.conf"
/nix/var/nix/profiles/default/bin/nix build -L --out-link "$RUNNER_TEMP/result" '.#hydraJobs.aarch64-darwin."aarch64-darwin-ios:lib:simplex-chat"'
mkdir -p "$out"
cp "$RUNNER_TEMP"/result/pkg-ios-aarch64-swift-json.zip "$out"

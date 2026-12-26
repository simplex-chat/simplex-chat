#!/bin/bash

set -euo pipefail

os=$1
arch=$2
if [ "$os" = windows ]; then
  export PATH=$PATH:/c/ghcup/bin:$(echo /c/tools/ghc-*/bin || echo)
fi
SKIP_VLC=1 "scripts/desktop/build-lib-$os.sh"
mkdir -p core
tar -C "apps/multiplatform/common/src/commonMain/cpp/desktop/libs/$os-$arch" -czf core/desktop-core.tar.gz .

#!/bin/bash
set -euo pipefail

core=$1
abi=$2
out=$3
hash_seed=${4:-}
image=sx-local-android
container=sx-builder-android
src=$PWD
work=$RUNNER_TEMP/apk-build

case $abi in
  arm64-v8a) arch=aarch64 ;;
  armeabi-v7a) arch=armv7a ;;
esac
vercode=$(awk -F'=' '/android.version_code=/ {print $2}' apps/multiplatform/gradle.properties)

mkdir -p "$out" "$work/core" "$work/context" "$work/nix/bin" "$work/nix/etc/profile.d"
tar -C "$work/core" -xzf "$core"
(cd "$work/core" && zip -X "$work/nix/core.zip" libsimplex.so)
: > "$work/nix/etc/profile.d/nix.sh"
cat > "$work/nix/bin/nix" << EOF
#!/bin/sh
mkdir -p result
cp "\$HOME/.nix-profile/core.zip" result/pkg-$arch-android-libsimplex.zip
EOF
chmod +x "$work/nix/bin/nix"

build_in_container() {
  docker build \
    -f Dockerfile.build \
    -t "$image" \
    --build-arg=USER_UID="$(id -u)" \
    --build-arg=USER_GID="$(id -g)" \
    "$work/context"
  docker run -t -d \
    --name "$container" \
    --device /dev/fuse \
    --cap-add SYS_ADMIN \
    --security-opt apparmor:unconfined \
    --security-opt seccomp:unconfined \
    -v "$src:/project" \
    -v "$work/nix:/home/builder/.nix-profile" \
    "$image"
  docker exec -i "$container" sh << EOF
cd /project/apps/multiplatform
./gradlew || ./gradlew
EOF
  docker exec -i "$container" sh << EOF
GRADLE_BIN=\$(find \$HOME/.gradle/wrapper/dists -name "gradle" -type f -executable 2>/dev/null | head -1)
export PATH="\$HOME/.nix-profile/bin:\$(dirname "\$GRADLE_BIN"):\$PATH"
ARCHES="$arch" ./scripts/android/build-android.sh -gs "$vercode" || ARCHES="$arch" ./scripts/android/build-android.sh -gs "$vercode"
EOF
}

build_on_runner() {
  sudo truncate -s 60G /apk.img
  sudo mkfs.ext4 -q -F -E hash_seed="$hash_seed" /apk.img
  sudo mkdir /apk
  sudo mount -o loop /apk.img /apk
  sudo chown "$USER" /apk
  cp -a "$src" /apk/src
  src=/apk/src
  sudo apt-get update
  sudo apt-get install -y zipalign
  sudo locale-gen en_US.UTF-8
  ln -s "$work/nix" "$HOME/.nix-profile"
  export GRADLE_USER_HOME=/apk/gradle JAVA_HOME=$JAVA_HOME_17_X64
  (cd "$src/apps/multiplatform" && { ./gradlew || ./gradlew; })
  gradle_bin=$(find "$GRADLE_USER_HOME/wrapper/dists" -name gradle -type f -executable)
  export PATH="$HOME/.nix-profile/bin:$(dirname "$gradle_bin"):$JAVA_HOME/bin:$PATH"
  export TZ=Pacific/Auckland LC_ALL=en_US.UTF-8
  cd "$src"
  ARCHES="$arch" taskset -c 0,1 ./scripts/android/build-android.sh -gs "$vercode" || ARCHES="$arch" taskset -c 0,1 ./scripts/android/build-android.sh -gs "$vercode"
}

if [ -n "$hash_seed" ]; then
  build_on_runner
else
  build_in_container
fi
cp "$src/simplex-chat-$abi.apk" "$out/"
sha256sum "$out/simplex-chat-$abi.apk"

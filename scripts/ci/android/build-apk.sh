#!/bin/bash
set -euo pipefail

cores=$1
out=$2
hash_seed=${3:-}
image=sx-local-android
container=sx-builder-android
src=$PWD
work=$RUNNER_TEMP/apk-build
vercode=$(awk -F'=' '/android.version_code=/ {print $2}' apps/multiplatform/gradle.properties)

mkdir -p "$out" "$work/context" "$work/nix/bin" "$work/nix/etc/profile.d"
: > "$work/nix/etc/profile.d/nix.sh"
cat > "$work/nix/bin/nix" << 'EOF'
#!/bin/sh
arch=${2##*x86_64-linux.}
arch=${arch%%-android:*}
mkdir -p result
cp "$HOME/.nix-profile/core-$arch.zip" "result/pkg-$arch-android-libsimplex.zip"
EOF
chmod +x "$work/nix/bin/nix"

abis=()
for dir in "$cores"/*; do
  abi=$(basename "$dir")
  case $abi in
    arm64-v8a) arch=aarch64 ;;
    armeabi-v7a) arch=armv7a ;;
  esac
  mkdir "$work/$abi"
  tar -C "$work/$abi" -xzf "$dir"/*.tar.gz
  (cd "$work/$abi" && zip -X "$work/nix/core-$arch.zip" libsimplex.so)
  abis+=("$abi:$arch")
done

retry() {
  "$@" || { sleep 300 && "$@"; } || { sleep 600 && "$@"; }
}

vercode_of() {
  case $1 in
    aarch64) echo $((vercode + 1)) ;;
    armv7a) echo "$vercode" ;;
  esac
}

build_image() {
  docker build \
    -f Dockerfile.build \
    -t "$image" \
    --build-arg=USER_UID="$(id -u)" \
    --build-arg=USER_GID="$(id -g)" \
    "$work/context"
}

start_container() {
  retry build_image
  docker run -t -d \
    --name "$container" \
    --device /dev/fuse \
    --cap-add SYS_ADMIN \
    --security-opt apparmor:unconfined \
    --security-opt seccomp:unconfined \
    -v "$src:/project" \
    -v "$work/nix:/home/builder/.nix-profile" \
    "$image"
}

gradle_in_container() {
  docker exec -i "$container" sh << EOF
cd /project/apps/multiplatform
./gradlew
EOF
}

apk_in_container() {
  docker exec -i "$container" sh << EOF
GRADLE_BIN=\$(find \$HOME/.gradle/wrapper/dists -name "gradle" -type f -executable 2>/dev/null | head -1)
export PATH="\$HOME/.nix-profile/bin:\$(dirname "\$GRADLE_BIN"):\$PATH"
ARCHES="$1" ./scripts/android/build-android.sh -gs "$(vercode_of "$1")"
EOF
}

start_runner() {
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
}

gradle_on_runner() {
  (cd "$src/apps/multiplatform" && ./gradlew)
}

apk_on_runner() {
  local gradle_bin
  gradle_bin=$(find "$GRADLE_USER_HOME/wrapper/dists" -name gradle -type f -executable)
  (
    export PATH="$HOME/.nix-profile/bin:$(dirname "$gradle_bin"):$JAVA_HOME/bin:$PATH"
    export TZ=Pacific/Auckland LC_ALL=en_US.UTF-8
    cd "$src"
    ARCHES="$1" taskset -c 0,1 ./scripts/android/build-android.sh -gs "$(vercode_of "$1")"
  )
}

release_on_runner() {
  (
    export TZ=Pacific/Auckland LC_ALL=en_US.UTF-8
    cd "$src/apps/multiplatform"
    taskset -c 0,1 ./gradlew -Psimplex.assets.dir=../../assets -Pandroid.version_code="$1" \
      -Pandroid.injected.signing.store.file="$work/release.jks" \
      -Pandroid.injected.signing.store.password=release \
      -Pandroid.injected.signing.key.alias=key0 \
      -Pandroid.injected.signing.key.password=release \
      clean :android:assembleFossRelease
  )
}

if [ -n "$hash_seed" ]; then
  start_runner
  where=on_runner
else
  start_container
  where=in_container
fi
retry "gradle_$where"
for entry in "${abis[@]}"; do
  abi=${entry%%:*}
  retry "apk_$where" "${entry##*:}"
  cp "$src/simplex-chat-$abi.apk" "$out/"
  git -C "$src" reset -q --hard
  git -C "$src" clean -q -dfx
done
if [ -n "$hash_seed" ] && [ ${#abis[@]} = 2 ]; then
  for entry in "${abis[@]}"; do
    abi_libs=$src/apps/multiplatform/common/src/commonMain/cpp/android/libs/${entry%%:*}
    mkdir -p "$abi_libs"
    unzip -q "$work/nix/core-${entry##*:}.zip" -d "$abi_libs"
  done
  printf 'compression.level=5\n' > "$src/apps/multiplatform/local.properties"
  "$JAVA_HOME/bin/keytool" -genkeypair -keystore "$work/release.jks" -storepass release -keypass release -alias key0 \
    -keyalg RSA -keysize 4096 -validity 10000 -dname CN=release
  retry release_on_runner "$(vercode_of armv7a)"
  cp "$src"/apps/multiplatform/android/build/outputs/apk/foss/release/simplex-armv7a.apk "$out/"
  retry release_on_runner "$(vercode_of aarch64)"
  cp "$src"/apps/multiplatform/android/build/outputs/apk/foss/release/simplex.apk "$out/"
fi
sha256sum "$out"/*.apk

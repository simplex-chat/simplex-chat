#!/bin/bash
set -euo pipefail

image=registry.gitlab.com/fdroid/fdroidserver:buildserver-trixie@sha256:dee12d536b891127ee984a699ce6542486f652b740f9f8ed56a9fa5b9c8a2bf2
fdroidserver_commit=e9dcaa11bccec6c0376563055756f7d96eb45ce5
appid=chat.simplex.app

on_runner() {
  local cores=$1 signed=$2 out=$3 work=$RUNNER_TEMP/fdroid dir abi arch
  mkdir -p "$out" "$work/binaries" "$work/cores"
  for dir in "$cores"/*; do
    abi=$(basename "$dir")
    case $abi in
      arm64-v8a) arch=aarch64 ;;
      armeabi-v7a) arch=armv7a ;;
    esac
    mkdir "$work/$abi"
    tar -C "$work/$abi" -xzf "$dir"/*.tar.gz
    (cd "$work/$abi" && zip -X "$work/cores/core-$arch.zip" libsimplex.so)
  done
  cp "$signed"/simplex.apk "$signed"/simplex-armv7a.apk "$work/binaries/"
  docker run --rm --privileged \
    -e VERSION_NAME="$(sed -n 's/^android.version_name=//p' apps/multiplatform/gradle.properties)" \
    -e VERSION_CODE="$(sed -n 's/^android.version_code=//p' apps/multiplatform/gradle.properties)" \
    -e COMMIT="$(git rev-parse HEAD)" \
    -v "$PWD:/src:ro" \
    -v "$work:/work" \
    "$image" bash /src/scripts/ci/android/fdroid-build.sh in_container
  cp -r "$work/out/." "$out/"
}

build_entry() {
  local wait
  for wait in 0 300 600; do
    sleep "$wait"
    apt-get install -y sudo
    rm -rf "$home_vagrant/build" "$ANDROID_HOME/ndk" /nix
    if $fdroid build --verbose --test --refresh-scanner --on-server --no-tarball "$appid:$1" 2>&1 | tee "/work/out/build-$1.log"; then
      return 0
    fi
    if grep -q 'supplied reference binary but failed' "/work/out/build-$1.log"; then
      return 1
    fi
  done
  return 1
}

in_container() {
  . /etc/profile.d/bsenv.sh
  local code_arm64=$((VERSION_CODE + 1)) code signer fdroid status=0 binaries=https://localhost:8443
  mkdir -p /work/out /work/tls
  apt-get update
  apt-get dist-upgrade
  apt-get install -y openjdk-21-jdk-headless openssl
  update-alternatives --set java /usr/lib/jvm/java-21-openjdk-amd64/bin/java
  sdkmanager "platform-tools" "build-tools;31.0.0"
  rm -rf "$fdroidserver"
  git clone -q https://gitlab.com/fdroid/fdroidserver.git "$fdroidserver"
  git -C "$fdroidserver" checkout -q "$fdroidserver_commit"
  git -C "$home_vagrant/gradlew-fdroid" pull -q
  cp -a /src "$home_vagrant/simplex-chat"
  mkdir -p "$home_vagrant/.nix-profile/etc/profile.d" "$home_vagrant/metadata" "$home_vagrant/.android" "$home_vagrant/.gradle"
  : > "$home_vagrant/.nix-profile/etc/profile.d/nix.sh"
  cp /work/cores/core-*.zip "$home_vagrant/.nix-profile/"
  cat > /usr/local/bin/nix << 'EOF'
#!/bin/sh
arch=${2##*x86_64-linux.}
arch=${arch%%-android:*}
mkdir -p result
cp "$HOME/.nix-profile/core-$arch.zip" "result/pkg-$arch-android-libsimplex.zip"
EOF
  chmod +x /usr/local/bin/nix

  openssl req -x509 -newkey rsa:2048 -nodes -days 1 -subj /CN=localhost -addext subjectAltName=DNS:localhost \
    -keyout /work/tls/key.pem -out /work/tls/cert.pem 2> /dev/null
  python3 -c '
import functools, http.server, ssl
handler = functools.partial(http.server.SimpleHTTPRequestHandler, directory="/work/binaries")
server = http.server.ThreadingHTTPServer(("127.0.0.1", 8443), handler)
context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
context.load_cert_chain("/work/tls/cert.pem", "/work/tls/key.pem")
server.socket = context.wrap_socket(server.socket, server_side=True)
server.serve_forever()
' &
  export REQUESTS_CA_BUNDLE=/work/tls/cert.pem
  signer=$("$ANDROID_HOME/build-tools/31.0.0/apksigner" verify --print-certs /work/binaries/simplex.apk | sed -n 's/^Signer #1 certificate SHA-256 digest: //p')
  sed -e "s|@REPO@|$home_vagrant/simplex-chat|" -e "s|@VERSION_NAME@|$VERSION_NAME|" \
    -e "s|@VERSION_CODE@|$VERSION_CODE|" -e "s|@VERSION_CODE_ARM64@|$code_arm64|" \
    -e "s|@COMMIT@|$COMMIT|" -e "s|@BINARIES@|$binaries|" -e "s|@SIGNER@|$signer|" \
    /src/scripts/ci/android/fdroid/chat.simplex.app.yml > "$home_vagrant/metadata/$appid.yml"
  cp "$home_vagrant/metadata/$appid.yml" /work/out/
  cp "$fdroidserver/tests/keystore.jks" "$home_vagrant/"
  sed -n -e '/^repo_keyalias:/p' -e '/^keystore/p' -e '/^keypass:/p' -e '/^keydname:/p' \
    "$fdroidserver/tests/config.yml" > "$home_vagrant/config.yml"
  chmod 0600 "$home_vagrant/config.yml"
  chown -R vagrant:vagrant "$home_vagrant"

  fdroid="sudo --preserve-env --user vagrant env PATH=$fdroidserver:$(sudo --user vagrant -i printenv PATH) PYTHONPATH=$fdroidserver:$fdroidserver/examples PYTHONUNBUFFERED=true HOME=$home_vagrant GRADLE_USER_HOME=$home_vagrant/.gradle fdroid"
  cd "$home_vagrant"
  for code in "$VERSION_CODE" "$code_arm64"; do
    build_entry "$code" || status=1
    cp "tmp/${appid}_$code.apk" /work/out/ || status=1
    grep -q 'compared built binary to supplied reference binary successfully' "/work/out/build-$code.log" || status=1
    grep -q 'supplied reference binary has allowed signer' "/work/out/build-$code.log" || status=1
  done
  sha256sum /work/out/*.apk /work/binaries/*.apk
  [ $status = 0 ] || return $status

  apt-get install -y sudo
  mkdir -p unsigned/binaries
  cp tmp/"$appid"_*.apk unsigned/
  cp tmp/binaries/*.apk unsigned/binaries/
  chown -R vagrant:vagrant unsigned
  $fdroid publish --verbose --error-on-failed "$appid" 2>&1 | tee /work/out/publish-binaries.log || status=1

  rm -rf repo unsigned
  mkdir unsigned
  cp tmp/"$appid"_*.apk unsigned/
  grep -v -e '^    binary:' -e '^AllowedAPKSigningKeys:' "/work/out/$appid.yml" > "metadata/$appid.yml"
  chown -R vagrant:vagrant unsigned metadata
  $fdroid signatures --verbose /work/binaries/simplex.apk /work/binaries/simplex-armv7a.apk
  $fdroid publish --verbose --error-on-failed "$appid" 2>&1 | tee /work/out/publish-signatures.log || status=1
  for apk in "$VERSION_CODE:simplex-armv7a" "$code_arm64:simplex"; do
    code=${apk%%:*}
    if cmp -s repo/"${appid}_${code}"_*.apk "/work/binaries/${apk##*:}.apk"; then
      echo "$appid:$code: F-Droid's build with the signature of ${apk##*:}.apk implanted is equal to it"
    else
      echo "::error::$appid:$code: F-Droid's build with the signature of ${apk##*:}.apk implanted differs from it"
      status=1
    fi
  done
  ls -la repo
  return $status
}

"$@"

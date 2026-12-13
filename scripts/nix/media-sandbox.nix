# The libraries of the media sandbox and its module generated from them, for the nix builds, whose flake source has
# no git submodules: the libraries are fetched at the commits of cbits/media-sandbox/tools/sources.json, which the
# submodules also pin (tools/sources.py).
{ pkgs }:
let
  lib = pkgs.lib;
  sources = builtins.fromJSON (builtins.readFile ../../cbits/media-sandbox/tools/sources.json);
  fetch = name: pkgs.fetchgit { inherit (sources.${name}) url rev hash; fetchSubmodules = false; };
  copyLibraries = dir: lib.concatMapStrings (name: ''
    rm -rf ${dir}/${name}
    mkdir -p $(dirname ${dir}/${name})
    cp -R ${fetch name} ${dir}/${name}
    chmod -R u+w ${dir}/${name}
  '') (builtins.attrNames sources);

  wasiSdkLines = lib.filter (line: line != "") (lib.splitString "\n" (builtins.readFile ../../cbits/media-sandbox/tools/wasi-sdk.txt));
  wasiSdkVersion = builtins.head wasiSdkLines;
  wasiSdkHost = {
    "x86_64-linux" = "x86_64-linux";
    "aarch64-linux" = "arm64-linux";
    "x86_64-darwin" = "x86_64-macos";
    "aarch64-darwin" = "arm64-macos";
  }.${pkgs.stdenv.buildPlatform.system};
  wasiSdkSha256 = lib.last (lib.splitString " " (lib.findFirst (line: lib.hasPrefix "${wasiSdkHost} " line) null wasiSdkLines));
  wasiSdk = pkgs.stdenv.mkDerivation {
    pname = "wasi-sdk";
    version = wasiSdkVersion;
    src = pkgs.fetchurl {
      url = "https://github.com/WebAssembly/wasi-sdk/releases/download/wasi-sdk-${lib.head (lib.splitString "." wasiSdkVersion)}/wasi-sdk-${wasiSdkVersion}-${wasiSdkHost}.tar.gz";
      sha256 = wasiSdkSha256;
    };
    nativeBuildInputs = lib.optional pkgs.stdenv.buildPlatform.isLinux pkgs.autoPatchelfHook;
    buildInputs = lib.optionals pkgs.stdenv.buildPlatform.isLinux [ pkgs.stdenv.cc.cc.lib pkgs.zlib pkgs.ncurses ];
    # libedit of lldb, which the generation does not run
    autoPatchelfIgnoreMissingDeps = [ "libtinfo.so.6" ];
    dontConfigure = true;
    dontBuild = true;
    dontStrip = true;
    installPhase = "mkdir -p $out && cp -R . $out";
  };

  wasm2c = pkgs.stdenv.mkDerivation {
    pname = "wasm2c";
    version = "1.0.42";
    src = pkgs.runCommand "wabt-source" { } ''
      mkdir -p $out
      ${copyLibraries "$out"}
    '' + "/wabt";
    patches = lib.filesystem.listFilesRecursive ../../cbits/media-sandbox/patches/wabt;
    nativeBuildInputs = [ pkgs.cmake pkgs.python3 ];
    cmakeFlags = [ "-DBUILD_TESTS=OFF" "-DBUILD_LIBWASM=OFF" "-DWITH_WASI=OFF" ];
    buildPhase = "cmake --build . --target wasm2c --parallel $NIX_BUILD_CORES";
    installPhase = "mkdir -p $out/bin && cp wasm2c $out/bin/";
  };

  generated = pkgs.runCommand "media-sandbox-module" { nativeBuildInputs = [ pkgs.python3 ]; } ''
    cp -R ${../../cbits/media-sandbox} sandbox
    chmod -R u+w sandbox
    ${copyLibraries "sandbox"}
    WASI_SDK=${wasiSdk} WASM2C=${wasm2c}/bin/wasm2c bash sandbox/tools/generate.sh
    mkdir -p $out
    cp sandbox/generated/image-wasm.c sandbox/generated/image-wasm.h sandbox/generated/profiles.h $out/
  '';
in
{
  # run in the source of simplex-chat before its library is configured
  preConfigure = ''
    ${copyLibraries "cbits/media-sandbox"}
    mkdir -p cbits/media-sandbox/generated
    cp ${generated}/* cbits/media-sandbox/generated/
  '';
}

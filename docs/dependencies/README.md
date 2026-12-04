# SimpleX Chat and SimpleX servers dependencies

[Compact ICC Profiles](https://github.com/saucecontrol/Compact-ICC-Profiles): Display P3 colour profile of resized images ([CC0 1.0](./licences/apps/compact-icc-profiles/license))

[Emscripten](https://github.com/emscripten-core/emscripten): SSE2 intrinsics in WebAssembly SIMD for libwebp of the sandboxed image decoders ([MIT or NCSA](./licences/apps/emscripten/LICENSE))

[libspng](https://github.com/randy408/libspng): PNG decoding and encoding of resized images ([BSD-2-clause](./licences/apps/libspng/LICENSE) and [libpng-2.0](./licences/apps/libspng/LICENSE-libpng))

[libtiff](https://gitlab.com/libtiff/libtiff): TIFF decoding of images ([libtiff](./licences/apps/libtiff/LICENSE.md))

[libwebp](https://chromium.googlesource.com/webm/libwebp): WebP decoding of images and animations ([BSD-3-clause](./licences/apps/libwebp/COPYING) and [patent grant](./licences/apps/libwebp/PATENTS))

[miniz](https://github.com/richgel999/miniz): zlib compression and decompression for libspng ([MIT](./licences/apps/miniz/LICENSE))

[mozjpeg](https://github.com/mozilla/mozjpeg): JPEG decoding and encoding of resized images ([IJG and BSD-3-clause](./licences/apps/mozjpeg/LICENSE.md)). This software is based in part on the work of the Independent JPEG Group.

[SIMDe](https://github.com/simd-everywhere/simde): WebAssembly SIMD of the sandboxed image decoders, translated to the SIMD of the device ([MIT](./licences/apps/simde/COPYING))

[SQLCipher](https://github.com/sqlcipher/sqlcipher): Extension of [SQLite](https://sqlite.org) with encryption ([BSD-style](./licences/apps/sqlcipher/LICENSE.md))

[stb_image_resize](https://github.com/nothings/stb): image scaling ([MIT or public domain](./licences/apps/stb_image_resize/LICENSE))

[vlc](https://github.com/videolan/vlc): VLC media player library ([LGPLv2](./licences/apps/vlc/COPYING.LIB))

[wasi-libc](https://github.com/WebAssembly/wasi-libc): the C library of the sandboxed image decoders ([MIT](./licences/apps/wasi-libc/COPYRIGHT-musl) for musl and [BSD-2-clause](./licences/apps/wasi-libc/LICENSE-cloudlibc) for cloudlibc)

[wasm2c](https://github.com/WebAssembly/wabt): the runtime of the image decoders compiled to WebAssembly and translated to C, which decode JPEG, PNG, WebP, GIF, BMP and TIFF images in a sandbox ([Apache-2.0](./licences/apps/wasm2c/LICENSE))

[WebRTC](https://webrtc.googlesource.com/src/): RTC for calls ([BSD-3-clause](./licences/apps/webrtc/LICENSE))

[Wuffs](https://github.com/google/wuffs): GIF decoding of images and animations, and BMP decoding ([MIT and Apache-2.0](./licences/apps/wuffs/LICENSE))

[zlib](https://github.com/madler/zlib): decompression of Deflate data in TIFF images ([Zlib](./licences/apps/zlib/LICENSE))

[Haskell dependencies](./HASKELL.md).

The WebP test images in [tests/fixtures/webp](../../tests/fixtures/webp) are made from the repository's own test images [test.jpg](../../tests/fixtures/test.jpg) and [logo-large-rgba.png](../../tests/fixtures/logo-large-rgba.png) and from images of one colour by cwebp of libwebp 1.6.0, `animated.webp` and `animated-4097x128.webp` with two frames of `lossy.webp`, and are distributed under the licence of this repository.

The AVIF test image [tests/fixtures/avif/white_1x1.avif](../../tests/fixtures/avif/white_1x1.avif), one white pixel, is the test image `white_1x1.avif` of [libavif](https://github.com/AOMediaCodec/libavif) 1.4.2 and is distributed under the licence of libavif ([BSD-2-clause](../../tests/fixtures/avif/LICENSE)).

The AVIF test image [tests/fixtures/avif/grey_4400x64.avif](../../tests/fixtures/avif/grey_4400x64.avif), one AV1 frame of 4400 by 64 grey pixels written for this repository, is distributed under the licence of this repository.

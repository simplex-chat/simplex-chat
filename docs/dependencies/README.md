# SimpleX Chat and SimpleX servers dependencies

[Compact ICC Profiles](https://github.com/saucecontrol/Compact-ICC-Profiles): Display P3 colour profile of resized images, and the sRGB, Display P3 and grey profiles into which colours are converted by the sandboxed image decoders ([CC0 1.0](./licences/apps/compact-icc-profiles/license))

[Emscripten](https://github.com/emscripten-core/emscripten): SSE2 intrinsics in WebAssembly SIMD for libwebp of the sandboxed image decoders ([MIT or NCSA](./licences/apps/emscripten/LICENSE))

[libspng](https://github.com/randy408/libspng): PNG decoding and encoding of resized images ([BSD-2-clause](./licences/apps/libspng/LICENSE) and [libpng-2.0](./licences/apps/libspng/LICENSE-libpng))

[libtiff](https://gitlab.com/libtiff/libtiff): TIFF decoding of images ([libtiff](./licences/apps/libtiff/LICENSE.md), with the [notices](./licences/apps/libtiff/NOTICES) of its source files)

[libwebp](https://chromium.googlesource.com/webm/libwebp): WebP decoding of images and animations ([BSD-3-clause](./licences/apps/libwebp/COPYING) and [patent grant](./licences/apps/libwebp/PATENTS))

[miniz](https://github.com/richgel999/miniz): zlib compression and decompression for libspng ([MIT](./licences/apps/miniz/LICENSE))

[mozjpeg](https://github.com/mozilla/mozjpeg): JPEG decoding and encoding of resized images ([IJG and BSD-3-clause](./licences/apps/mozjpeg/LICENSE.md)). This software is based in part on the work of the Independent JPEG Group.

[SIMDe](https://github.com/simd-everywhere/simde): WebAssembly SIMD of the sandboxed image decoders, translated to the SIMD of the device ([MIT](./licences/apps/simde/COPYING))

[skcms](https://skia.googlesource.com/skcms): conversion of the colours of ICC profiles by the sandboxed image decoders ([BSD-3-clause](./licences/apps/skcms/LICENSE))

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

The GIF test image [tests/fixtures/gif/animated-4320x4321.gif](../../tests/fixtures/gif/animated-4320x4321.gif), two frames of one red pixel on a canvas of 4320 x 4321 pixels, is written byte by byte for the tests and is distributed under the licence of this repository.

The AVIF test image [tests/fixtures/avif/white_1x1.avif](../../tests/fixtures/avif/white_1x1.avif), one white pixel, is the test image `white_1x1.avif` of [libavif](https://github.com/AOMediaCodec/libavif) 1.4.2 and is distributed under the licence of libavif ([BSD-2-clause](../../tests/fixtures/avif/LICENSE)).

The AVIF test image [tests/fixtures/avif/grey_4400x64.avif](../../tests/fixtures/avif/grey_4400x64.avif), one AV1 frame of 4400 by 64 grey pixels written for this repository, is distributed under the licence of this repository.

The camera RAW test files in [tests/fixtures/raw](../../tests/fixtures/raw) are samples of [raw.pixls.us](https://raw.pixls.us), dedicated to the public domain ([CC0 1.0](../../tests/fixtures/raw/LICENSE)): `blackmagic.dng`, the sample of the Blackmagic Micro Cinema Camera (SHA-256 4c65b8cda205087cfb94d8931811e53e15eb4df538ad67c1b4a3e76c1185b277), and `nikon-d2h.nef`, the first 174458 bytes of the sample of the Nikon D2H (SHA-256 155edb938f884ea7372ce98d4ff5f965c3e413b43b95bc9923da6e92082cf914), its header, its first directory and the preview of that directory.

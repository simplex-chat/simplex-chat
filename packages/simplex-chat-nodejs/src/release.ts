// Written by scripts/ci/packages_release.py from the simplex-chat-libs releases.

export const LIBS_RELEASE = "core-7.2.0.1"

export const ADDON_RELEASE: string | undefined = "nodejs-addon-9b0b6a2"

export const SHA256: {readonly [asset: string]: string} = {
  "simplex-chat-libs-linux-aarch64.zip": "f910395e266feee44b7efc0344f941c7e4dcd2eb88623269d9c1ca5b7a4c4cf0",
  "simplex-chat-libs-linux-x86_64-postgres.zip": "3ab1b86f4ed1d598b0beaec5d87d16c7a049953999e60e2d431f71dc56656b0e",
  "simplex-chat-libs-linux-x86_64.zip": "6257e985a230bbe3919f6b1156cd6baeb7974ebf505ee8859aa6d3f900c5fa62",
  "simplex-chat-libs-macos-aarch64.zip": "c4a8ec549f957cedba1239c5d5923af53c152db47a406bc73f7809beb6fc746b",
  "simplex-chat-libs-macos-x86_64.zip": "933972437074eb1b105fe712ef07ad2718ea7528012cc87ced33da19d83d7961",
  "simplex-chat-libs-windows-x86_64.zip": "b5a2177acd9f3ac24c465894bc29af5ec24d47c20969be1144f06d7228a7e8b2",
  "simplex-chat-nodejs-linux-aarch64.node": "de09cf5653772370fbd1ab2b046a9a2b68f3d2a078103befb2d4eb3e11748ebb",
  "simplex-chat-nodejs-linux-x86_64.node": "b7424c150c42f392e490c7df695832ce659e0730c4bff09a7926ebf8565d680e",
  "simplex-chat-nodejs-macos-aarch64.node": "03a54b139bed1f51658c0e976631dc0475e489611c36a953383b1e0ee0e12cf0",
  "simplex-chat-nodejs-macos-x86_64.node": "d2e518f33e82972f7a52443d027f189a5f749155e14bae2c3469c2854857b4ed",
  "simplex-chat-nodejs-windows-x86_64.node": "abaeecac4b96d7f4997166595f0774e3ef52fc04c223894e33816f0683f891f6",
}

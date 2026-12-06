// Written by scripts/ci/packages_release.py from the simplex-chat-libs releases.

export const LIBS_RELEASE = "core-7.2.0.0"

export const ADDON_RELEASE: string | undefined = "nodejs-addon-9b0b6a2"

export const SHA256: {readonly [asset: string]: string} = {
  "simplex-chat-libs-linux-aarch64.zip": "ffd36d31d7b37b7283bead575e61d559e6e5be739433913bd046c4b87f41af2a",
  "simplex-chat-libs-linux-x86_64-postgres.zip": "5cbd0fe80f3e9a96aa6c9d0e7520f38e8389acdba22bf5077e217e00dcb62205",
  "simplex-chat-libs-linux-x86_64.zip": "7ac21f3102ad8364df2caf60f930aed79bd6ddf595322dcfd25316e8d4fc9aa6",
  "simplex-chat-libs-macos-aarch64.zip": "d2956eef21c7b11b62b4c72c472492a2e1ab022e71894399dd88ad642a39baac",
  "simplex-chat-libs-macos-x86_64.zip": "579548683d18c87e2dc3716e717bac1cf955b482cc84e6a492c78177a9345706",
  "simplex-chat-libs-windows-x86_64.zip": "aeee5b27be78e116386a14dfb1ee048a921d4f63005d5847b8b1dd6e1559e080",
  "simplex-chat-nodejs-linux-aarch64.node": "de09cf5653772370fbd1ab2b046a9a2b68f3d2a078103befb2d4eb3e11748ebb",
  "simplex-chat-nodejs-linux-x86_64.node": "b7424c150c42f392e490c7df695832ce659e0730c4bff09a7926ebf8565d680e",
  "simplex-chat-nodejs-macos-aarch64.node": "03a54b139bed1f51658c0e976631dc0475e489611c36a953383b1e0ee0e12cf0",
  "simplex-chat-nodejs-macos-x86_64.node": "d2e518f33e82972f7a52443d027f189a5f749155e14bae2c3469c2854857b4ed",
  "simplex-chat-nodejs-windows-x86_64.node": "abaeecac4b96d7f4997166595f0774e3ef52fc04c223894e33816f0683f891f6",
}

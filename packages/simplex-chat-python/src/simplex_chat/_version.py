"""Package version and the simplex-chat-libs release it loads.

Written by scripts/ci/packages_release.py prepare: it bumps the version
and pins new library releases with the SHA-256 of their assets.
"""

__version__ = "7.2.1"  # PEP 440 — read by hatchling for wheel metadata
LIBS_RELEASE = "core-7.2.0.1"  # simplex-chat-libs release tag
LIBS_SHA256 = {
    "simplex-chat-libs-linux-aarch64.zip": "f910395e266feee44b7efc0344f941c7e4dcd2eb88623269d9c1ca5b7a4c4cf0",
    "simplex-chat-libs-linux-x86_64-postgres.zip": "3ab1b86f4ed1d598b0beaec5d87d16c7a049953999e60e2d431f71dc56656b0e",
    "simplex-chat-libs-linux-x86_64.zip": "6257e985a230bbe3919f6b1156cd6baeb7974ebf505ee8859aa6d3f900c5fa62",
    "simplex-chat-libs-macos-aarch64.zip": "c4a8ec549f957cedba1239c5d5923af53c152db47a406bc73f7809beb6fc746b",
    "simplex-chat-libs-macos-x86_64.zip": "933972437074eb1b105fe712ef07ad2718ea7528012cc87ced33da19d83d7961",
    "simplex-chat-libs-windows-x86_64.zip": "b5a2177acd9f3ac24c465894bc29af5ec24d47c20969be1144f06d7228a7e8b2",
}

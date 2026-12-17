#!/usr/bin/env python3

import ctypes
import os
import sys
from pathlib import Path

resources, data, config = (Path(arg) for arg in sys.argv[1:4])
if os.name == "nt":
    os.add_dll_directory(str(resources))
    core = ctypes.CDLL(str(resources / "libsimplex.dll"))
else:
    core = ctypes.CDLL(str(resources / "libsimplex.so"))

core.hs_init.argtypes = [ctypes.c_void_p, ctypes.c_void_p]
core.chat_migrate_init.restype = ctypes.c_void_p
core.chat_migrate_init.argtypes = [ctypes.c_char_p, ctypes.c_char_p, ctypes.c_char_p, ctypes.POINTER(ctypes.c_void_p)]
core.chat_send_cmd.restype = ctypes.c_void_p
core.chat_send_cmd.argtypes = [ctypes.c_void_p, ctypes.c_char_p]
core.chat_close_store.restype = ctypes.c_void_p
core.chat_close_store.argtypes = [ctypes.c_void_p]


def text(pointer):
    return ctypes.string_at(pointer).decode()


core.hs_init(None, None)
data.mkdir(parents=True, exist_ok=True)
ctrl = ctypes.c_void_p()
migrated = text(core.chat_migrate_init(str(data / "simplex_v1").encode(), b"", b"yesUp", ctypes.byref(ctrl)))
print(f"database: {migrated}")
if '"type":"ok"' not in migrated:
    sys.exit(1)
created = text(core.chat_send_cmd(ctrl, b"/create user qttester"))
print(f"profile: {created[:200]}")
if '"activeUser"' not in created:
    sys.exit(1)
print(f"closed: {text(core.chat_close_store(ctrl))}")

config.mkdir(parents=True, exist_ok=True)
with open(config / "settings.properties", "a") as settings:
    settings.write("OnboardingStage=OnboardingComplete\nPrivacyDeliveryReceiptsSet=true\nDeveloperTools=true\nLogLevel=INFO\n")

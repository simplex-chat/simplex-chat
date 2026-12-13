import os
import sys

directory = sys.argv[1]
print("#include <stdint.h>")
for name, file in [("srgb_profile", "sRGB-v4.icc"), ("display_p3_profile", "DisplayP3-v4.icc"), ("srgb_grey_profile", "sGrey-v4.icc")]:
    with open(os.path.join(directory, file), "rb") as f:
        data = f.read()
    print()
    print(f"static const uint8_t {name}[] = {{")
    for k in range(0, len(data), 16):
        print("  " + " ".join(f"0x{b:02x}," for b in data[k : k + 16]))
    print("};")

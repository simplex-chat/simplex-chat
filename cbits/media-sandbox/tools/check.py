import re
import sys

GUARD = 2 << 20
LARGEST_ACCESS = 16
ACCESS = re.compile(r"\b\w+?(_default32)?\(wasm_rt_local_memory_base, wasm_rt_local_memory_size, [^,]+, \(u64\)\(\w+\)(?: \+ (\d+)u)?")
IMPORT = re.compile(r"\b(w2c_env|w2c_wasi__snapshot__preview1)_(\w+)\(struct \1\*")
REPLACED = re.compile(r"^#define (simde_\w+) ", re.M)
IMPORTS = {
    ("w2c_env", "format"),
    ("w2c_env", "memory"),
    ("w2c_env", "read"),
    ("w2c_env", "rows"),
    ("w2c_wasi__snapshot__preview1", "clock_time_get"),
    ("w2c_wasi__snapshot__preview1", "fd_close"),
    ("w2c_wasi__snapshot__preview1", "fd_seek"),
    ("w2c_wasi__snapshot__preview1", "fd_write"),
    ("w2c_wasi__snapshot__preview1", "proc_exit"),
}


def main():
    source, header, host = sys.argv[1:]
    guarded, checked = [], 0
    replaced = {name: 0 for name in REPLACED.findall(open(host).read())}
    for line in open(source):
        for match in ACCESS.finditer(line):
            if match.group(1):
                guarded.append(int(match.group(2) or 0))
            else:
                checked += 1
        for name in replaced:
            replaced[name] += line.count(name + "(")
    for name, calls in replaced.items():
        if not calls:
            sys.exit(f"module.c replaces {name}, which the module's C does not call")
        print(f"{name}: {calls} calls, replaced by module.c")
    if not guarded:
        sys.exit("no memory access of the module found")
    print(f"memory accesses: {len(guarded)} checked by the guard pages, with offsets up to {max(guarded)} bytes; {checked} bounds-checked")
    if max(guarded) + LARGEST_ACCESS > GUARD:
        sys.exit(f"an access checked by the guard pages can end beyond {GUARD} bytes past 4 GiB, the reserved region")
    imports = set(IMPORT.findall(open(header).read()))
    if imports != IMPORTS:
        sys.exit(f"the module imports {sorted(imports - IMPORTS)} and lacks {sorted(IMPORTS - imports)}")


main()

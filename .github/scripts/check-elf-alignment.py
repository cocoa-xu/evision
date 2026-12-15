#!/usr/bin/env python3
"""Verify that every ELF binary under the given paths has 64 KB PT_LOAD alignment."""

import os
import struct
import sys

PAGE_SIZE = 65536
PT_LOAD = 1


def check_elf(path):
    with open(path, "rb") as f:
        ident = f.read(16)
        if len(ident) < 16 or ident[:4] != b"\x7fELF":
            return []

        ei_class = ident[4]
        ei_data = ident[5]
        endian = "<" if ei_data == 1 else ">"

        if ei_class == 2:
            f.seek(32)
            (e_phoff,) = struct.unpack(endian + "Q", f.read(8))
            f.seek(54)
            e_phentsize, e_phnum = struct.unpack(endian + "HH", f.read(4))
            phdr_fmt = endian + "IIQQQQQQ"
        elif ei_class == 1:
            f.seek(28)
            (e_phoff,) = struct.unpack(endian + "I", f.read(4))
            f.seek(42)
            e_phentsize, e_phnum = struct.unpack(endian + "HH", f.read(4))
            phdr_fmt = endian + "IIIIIIII"
        else:
            return [f"{path}: unsupported ELF class {ei_class}"]

        phdr_size = struct.calcsize(phdr_fmt)
        loads = []
        errors = []
        for i in range(e_phnum):
            f.seek(e_phoff + i * e_phentsize)
            raw = f.read(phdr_size)
            if len(raw) < phdr_size:
                return [f"{path}: truncated program header {i}"]
            if ei_class == 2:
                p_type, _flags, p_offset, p_vaddr, _paddr, _filesz, p_memsz, p_align = struct.unpack(phdr_fmt, raw)
            else:
                p_type, p_offset, p_vaddr, _paddr, _filesz, p_memsz, _flags, p_align = struct.unpack(phdr_fmt, raw)
            if p_type != PT_LOAD:
                continue
            loads.append((p_vaddr, p_memsz, p_offset, p_align))
            if p_align < PAGE_SIZE or p_align % PAGE_SIZE != 0:
                errors.append(f"{path}: PT_LOAD[{i}] p_align={p_align:#x} (< {PAGE_SIZE:#x})")
            if (p_vaddr - p_offset) % PAGE_SIZE != 0:
                errors.append(
                    f"{path}: PT_LOAD[{i}] (vaddr={p_vaddr:#x} - offset={p_offset:#x}) % {PAGE_SIZE:#x} != 0"
                )

        if not loads:
            return [f"{path}: no PT_LOAD segments found"]

        loads.sort(key=lambda seg: seg[0])
        for (v0, m0, _, _), (v1, m1, _, _) in zip(loads, loads[1:]):
            if m0 > 0 and m1 > 0 and (v0 + m0 - 1) // PAGE_SIZE >= v1 // PAGE_SIZE:
                errors.append(
                    f"{path}: PT_LOAD segments overlap on 64 KB page "
                    f"({v0:#x}..{v0 + m0:#x} and {v1:#x}..{v1 + m1:#x})"
                )

        return errors


def iter_files(roots):
    for root in roots:
        if os.path.islink(root):
            continue
        if os.path.isfile(root):
            yield root
        elif os.path.isdir(root):
            for dirpath, _, filenames in os.walk(root):
                for name in sorted(filenames):
                    full = os.path.join(dirpath, name)
                    if not os.path.islink(full) and os.path.isfile(full):
                        yield full


def main(argv):
    if not argv:
        print("usage: check-elf-alignment.py <file-or-dir>...", file=sys.stderr)
        return 2

    checked = 0
    failures = []
    for path in iter_files(argv):
        with open(path, "rb") as f:
            if f.read(4) != b"\x7fELF":
                continue
        checked += 1
        failures.extend(check_elf(path))

    if checked == 0:
        print(f"error: no ELF binaries found under {argv}", file=sys.stderr)
        return 1

    if failures:
        for msg in failures:
            print(f"FAIL: {msg}", file=sys.stderr)
        return 1

    print(f"OK: {checked} ELF binary(s) aligned to {PAGE_SIZE // 1024} KB.")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))

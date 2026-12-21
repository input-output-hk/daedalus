#!/usr/bin/env python3
"""Checks the files a Windows NSIS script ships against what is staged for it.

    dll-closure.py --nsis daedalus.nsi --bin <bridge>/bin --staged <list>

--staged names a file listing, one per line, every file name the staging puts
beside the NSIS script. The check fails when:

  * a File line without /nonfatal names a file that is not staged;
  * a shipped executable or DLL imports a DLL that is neither shipped nor a
    Windows system DLL;
  * a shipped executable or DLL imports a symbol, or an ordinal, that the
    shipped copy of the DLL does not export.

The bridge copies several programs' bin directories into one, so a DLL that
two of them bring is the copy of the program copied last. The symbol check
reads the copy that is shipped, whichever program it came from.
"""

import argparse
import os
import re
import struct
import sys

# Windows system DLLs, which the installer does not ship. The api-ms-win- and
# ext-ms- API sets are recognised by prefix.
SYSTEM_DLLS = {
    "advapi32.dll",
    "bcrypt.dll",
    "bcryptprimitives.dll",
    "cfgmgr32.dll",
    "comctl32.dll",
    "comdlg32.dll",
    "crypt32.dll",
    "dbghelp.dll",
    "dnsapi.dll",
    "gdi32.dll",
    "imm32.dll",
    "iphlpapi.dll",
    "kernel32.dll",
    "ktmw32.dll",
    "mpr.dll",
    "msvcrt.dll",
    "mswsock.dll",
    "ncrypt.dll",
    "netapi32.dll",
    "normaliz.dll",
    "ntdll.dll",
    "ole32.dll",
    "oleaut32.dll",
    "pdh.dll",
    "powrprof.dll",
    "propsys.dll",
    "psapi.dll",
    "rpcrt4.dll",
    "secur32.dll",
    "setupapi.dll",
    "shell32.dll",
    "shlwapi.dll",
    "ucrtbase.dll",
    "user32.dll",
    "userenv.dll",
    "uxtheme.dll",
    "version.dll",
    "winhttp.dll",
    "wininet.dll",
    "winmm.dll",
    "wintrust.dll",
    "wldap32.dll",
    "ws2_32.dll",
    "wsock32.dll",
    "wtsapi32.dll",
}


def is_system(name):
    lower = name.lower()
    return (
        lower.startswith("api-ms-win-")
        or lower.startswith("ext-ms-")
        or lower in SYSTEM_DLLS
    )


class PE:
    """The import and export tables of a PE file."""

    def __init__(self, path):
        with open(path, "rb") as f:
            self.data = f.read()
        data = self.data
        if data[:2] != b"MZ":
            raise ValueError("not a PE file")
        pe = struct.unpack_from("<I", data, 0x3C)[0]
        if data[pe : pe + 4] != b"PE\0\0":
            raise ValueError("no PE signature")
        coff = pe + 4
        (_, sections, _, _, _, optional_size, self.characteristics) = (
            struct.unpack_from("<HHIIIHH", data, coff)
        )
        optional = coff + 20
        magic = struct.unpack_from("<H", data, optional)[0]
        if magic == 0x20B:
            self.wide = True
            directories = optional + 112
            count = struct.unpack_from("<I", data, optional + 108)[0]
        elif magic == 0x10B:
            self.wide = False
            directories = optional + 96
            count = struct.unpack_from("<I", data, optional + 92)[0]
        else:
            raise ValueError(f"unknown optional header magic {magic:#x}")
        self.directories = [
            struct.unpack_from("<II", data, directories + 8 * i)
            for i in range(min(count, 16))
        ]
        table = optional + optional_size
        self.sections = []
        for i in range(sections):
            virtual_size, address, raw_size, raw = struct.unpack_from(
                "<IIII", data, table + 40 * i + 8
            )
            self.sections.append((address, max(virtual_size, raw_size), raw))

    def offset(self, rva):
        for address, size, raw in self.sections:
            if address <= rva < address + size:
                return rva - address + raw
        raise ValueError(f"RVA {rva:#x} is in no section")

    def string(self, rva):
        start = self.offset(rva)
        end = self.data.index(b"\0", start)
        return self.data[start:end].decode("ascii", "replace")

    def directory(self, index):
        if index < len(self.directories):
            return self.directories[index]
        return (0, 0)

    def thunks(self, rva):
        size, fmt, flag = (8, "<Q", 1 << 63) if self.wide else (4, "<I", 1 << 31)
        offset = self.offset(rva)
        while True:
            value = struct.unpack_from(fmt, self.data, offset)[0]
            if value == 0:
                return
            if value & flag:
                yield ("ordinal", value & 0xFFFF)
            else:
                yield ("name", self.string((value & 0x7FFFFFFF) + 2))
            offset += size

    def imports(self):
        """{DLL name: {("name", symbol) or ("ordinal", n)}}, delay loads included."""
        found = {}
        rva, _ = self.directory(1)
        if rva:
            offset = self.offset(rva)
            while True:
                names, _, _, name, addresses = struct.unpack_from(
                    "<IIIII", self.data, offset
                )
                if name == 0 and addresses == 0:
                    break
                found.setdefault(self.string(name), set()).update(
                    self.thunks(names or addresses)
                )
                offset += 20
        rva, _ = self.directory(13)
        if rva:
            offset = self.offset(rva)
            while True:
                _, name, _, _, names = struct.unpack_from("<IIIII", self.data, offset)
                if name == 0:
                    break
                symbols = found.setdefault(self.string(name), set())
                if names:
                    symbols.update(self.thunks(names))
                offset += 32
        return found

    def exports(self):
        """(names, (first ordinal, last ordinal + 1))."""
        rva, _ = self.directory(0)
        if not rva:
            return set(), (0, 0)
        offset = self.offset(rva)
        base, functions, count, _, names_rva = struct.unpack_from(
            "<IIIII", self.data, offset + 16
        )
        names = set()
        if count:
            table = self.offset(names_rva)
            for i in range(count):
                names.add(
                    self.string(struct.unpack_from("<I", self.data, table + 4 * i)[0])
                )
        return names, (base, base + functions)


def file_lines(nsis):
    required, optional = [], []
    pattern = re.compile(r'\s*File\s+(/nonfatal\s+)?"([^"]+)"\s*$')
    with open(nsis, encoding="utf-8") as f:
        for line in f:
            match = pattern.match(line)
            if match:
                (optional if match.group(1) else required).append(match.group(2))
    return required, optional


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--nsis", required=True)
    parser.add_argument("--bin", required=True)
    parser.add_argument("--staged", required=True)
    args = parser.parse_args()

    with open(args.staged, encoding="utf-8") as f:
        staged = {line.strip() for line in f if line.strip()}
    required, optional = file_lines(args.nsis)
    failures = []

    for name in required:
        if name not in staged:
            failures.append(f'File "{name}" names a file the staging does not provide')

    shipped = {name for name in required + optional if name in staged}
    by_lower = {name.lower(): name for name in shipped}
    tables = {}
    for name in sorted(shipped):
        path = os.path.join(args.bin, name)
        if not os.path.isfile(path):
            continue
        with open(path, "rb") as f:
            if f.read(2) != b"MZ":
                continue
        tables[name] = PE(path)

    exports = {name: pe.exports() for name, pe in tables.items()}
    system = set()
    resolved = 0
    for name, pe in sorted(tables.items()):
        for dll, symbols in sorted(pe.imports().items()):
            if is_system(dll):
                system.add(dll.lower())
                continue
            target = by_lower.get(dll.lower())
            if target is None:
                carried = os.path.exists(os.path.join(args.bin, dll))
                failures.append(
                    f"{name} imports {dll}, which the installer does not ship"
                    + (" (the bridge has it)" if carried else " (nor does the bridge have it)")
                )
                continue
            if target not in exports:
                failures.append(f"{name} imports {dll}, and the shipped {target} is not a PE file")
                continue
            names, (first, end) = exports[target]
            for kind, symbol in sorted(symbols, key=str):
                if kind == "name" and symbol not in names:
                    failures.append(f"{name} imports {symbol} from {dll}, which the shipped {target} does not export")
                elif kind == "ordinal" and not first <= symbol < end:
                    failures.append(f"{name} imports ordinal {symbol} from {dll}, outside the shipped {target}'s exports")
                else:
                    resolved += 1

    imported = {
        dll.lower() for pe in tables.values() for dll in pe.imports()
    }
    unused = sorted(
        entry
        for entry in os.listdir(args.bin)
        if entry.lower().endswith(".dll") and entry.lower() not in imported
    )

    print(f"shipped executables and DLLs: {len(tables)}")
    for name in sorted(tables):
        print(f"  {name}")
    print(f"imports resolved against shipped DLLs: {resolved}")
    print(f"system DLLs imported: {' '.join(sorted(system))}")
    print(f"bridge DLLs that no shipped file imports: {' '.join(unused) or 'none'}")
    if failures:
        for failure in failures:
            print(f"FAILED: {failure}", file=sys.stderr)
        sys.exit(1)
    print("ok: every shipped file is staged, every import is shipped or a system DLL, and every imported symbol is exported")


if __name__ == "__main__":
    main()

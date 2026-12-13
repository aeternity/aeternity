#!/usr/bin/env python3
"""Repair access to packaged Erlang code and native libraries in the Arch release."""

import argparse
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import sys
import tempfile

CODE_FILE = re.compile(r"[^/]+/ebin/[^/]+\.(?:beam|app|appup)\Z")


NATIVE_FILE = re.compile(r"[^/]+/priv/(?:[^/]+/)*[^/]+\.so(?:\.[0-9]+)*\Z")


def is_code_file(relative):
    return CODE_FILE.fullmatch(relative) or NATIVE_FILE.fullmatch(relative)


def grant(path, bits, directory=False):
    st = path.lstat()
    expected = stat.S_ISDIR if directory else stat.S_ISREG
    if not expected(st.st_mode) or path.resolve(strict=True) != path:
        raise ValueError(f"unexpected file type or symlink at {path}")
    mode = stat.S_IMODE(st.st_mode)
    if mode & bits == bits:
        return 0
    # Relx/build caches can share inodes. Detach an artifact before changing
    # permissions so another pathname outside the release keeps its own mode.
    if not directory and st.st_nlink > 1:
        with tempfile.NamedTemporaryFile(dir=path.parent, delete=False) as tmp:
            copy = Path(tmp.name)
        try:
            shutil.copy2(path, copy)
            if (st.st_uid, st.st_gid) != (os.geteuid(), copy.stat().st_gid):
                os.chown(copy, st.st_uid, st.st_gid)
            copy.chmod(mode | bits)
            copy.replace(path)
        finally:
            copy.unlink(missing_ok=True)
    else:
        path.chmod(mode | bits)
    return 1


def repair(lib, files):
    if not files:
        raise ValueError(f"no compiled application files found in {lib}")
    dirs = {lib}
    targets = set()
    owned = set(files)
    for path in files:
        relative = path.relative_to(lib)
        if ".." in relative.parts or path.parent.resolve(strict=True) != path.parent:
            raise ValueError(f"unexpected parent path for {path}")
        target = path
        if path.is_symlink():
            target = path.resolve(strict=True)
            priv = lib / relative.parts[0] / "priv"
            if (not NATIVE_FILE.fullmatch(relative.as_posix()) or
                    not target.is_relative_to(priv) or target not in owned):
                raise ValueError(f"unexpected library link: {path} -> {target}")
        for parent in relative.parents:
            dirs.add(lib / parent)
        targets.add(target)
    if not any(f.match("emcl-*/priv/emcl_nif.so") for f in files):
        raise ValueError(f"missing packaged emcl_nif.so under {lib}")
    count = sum(grant(d, 0o555, directory=True) for d in sorted(dirs))
    count += sum(grant(f, 0o444) for f in sorted(targets))
    return count


def installed_files(lib):
    listing = subprocess.check_output(["pacman", "-Qql", "aeternity"], text=True)
    prefix = str(lib) + "/"
    return [Path(line) for line in listing.splitlines()
            if line.startswith(prefix) and is_code_file(line[len(prefix):])]


def check_service_reads(files):
    # Pass names across stdin; the service user need not read the source checkout.
    reader = r"""import mmap, os, sys
for entry in sys.stdin.buffer.read().split(b'\0'):
    if not entry:
        continue
    path = os.fsdecode(entry)
    try:
        with open(path, 'rb') as payload:
            header = payload.read(4)
            if '/priv/' in path:
                if not header or (path.endswith('/emcl_nif.so') and header != b'\x7fELF'):
                    sys.exit(f'Invalid native library: {path}')
                if header == b'\x7fELF':
                    size = min(mmap.PAGESIZE, os.fstat(payload.fileno()).st_size)
                    with mmap.mmap(payload.fileno(), size, flags=mmap.MAP_PRIVATE,
                                   prot=mmap.PROT_READ | mmap.PROT_EXEC):
                        pass
    except OSError as exc:
        sys.exit(f'{path}: {exc}')
"""
    subprocess.run(["runuser", "-u", "aeternity", "-g", "aeternity", "--",
                    "/usr/bin/python3", "-I", "-c", reader],
                   input=b"\0".join(os.fsencode(f) for f in files), cwd="/", check=True)


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("tree", choices=("staged", "installed"))
    args = cli.parse_args()
    if args.tree == "staged":
        lib = Path(__file__).resolve().parents[1] / "_build/prod/rel/aeternity/lib"
        files = [p for pattern in ("*/ebin/*", "*/priv/**/*.so*") for p in lib.glob(pattern)
                 if is_code_file(p.relative_to(lib).as_posix())]
    else:
        lib = Path("/opt/aeternity/lib")
        files = installed_files(lib)
    changed = repair(lib, files)
    if args.tree == "installed":
        check_service_reads(files)
    print(f"{args.tree}: {len(files)} runtime files checked, {changed} modes repaired")


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, subprocess.CalledProcessError) as exc:
        sys.exit(str(exc))

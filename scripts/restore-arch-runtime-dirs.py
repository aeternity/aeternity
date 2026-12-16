#!/usr/bin/env python3
"""Compare shipped runtime directories with the installed aeternity MTREE."""

import argparse
import errno
import gzip
import os
from pathlib import Path, PurePosixPath
import re
import stat
import subprocess
import sys

PACKAGE = "aeternity"
PREFIX = ("opt", PACKAGE)
DIR_FLAGS = os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW
FORK_DIRS = {".genesis", ".minerva", ".fortuna", ".lima", ".ceres", ".arcus", ".salus"}


def in_scope(path):
    if path.parts[:2] != PREFIX or ".." in path.parts:
        return False
    rest = path.parts[2:]
    if not rest:
        return True
    head, *tail = rest
    if head == "bin":
        return tail in ([], ["hooks"], ["extensions"])
    if re.fullmatch(r"erts-[0-9][\w.+~-]*", head):
        return tail in ([], ["bin"])
    if head == "releases":
        return not tail or (len(tail) == 1 and re.fullmatch(r"[0-9][\w.+~-]*", tail[0]))
    if head == "lib":
        if not tail:
            return True
        if not re.fullmatch(r"[\w.-]+-[0-9][\w.+~-]*", tail[0]):
            return False
        return tail[1:] in ([], ["ebin"], ["include"], ["priv"],
                            ["priv", "bin"], ["priv", "lib"], ["priv", "extensions"])
    if head == "data":
        return tail in ([], ["aecore"]) or (len(tail) == 2 and tail[0] == "aecore" and tail[1] in FORK_DIRS)
    return False


def expected_dirs(lines):
    """Read ALPM's full-path MTREE records, including inherited properties."""
    defaults = {}
    selected = set()
    for raw in lines:
        words = raw.split()
        if not words or words[0].startswith("#"):
            continue
        name, *fields = words
        if name == "/unset":
            if "all" in fields:
                defaults.clear()
            for key in fields:
                defaults.pop(key, None)
            continue
        attrs = dict(field.split("=", 1) for field in fields if "=" in field)
        if name == "/set":
            defaults.update(attrs)
            continue
        if name == ".":
            continue
        if not name.startswith("./"):
            raise ValueError(f"unexpected MTREE entry {name!r}")
        path = PurePosixPath(name)
        if not in_scope(path):
            continue
        record = defaults | attrs
        if (record.get("type") == "dir" and record.get("uid") == record.get("gid") == "0"
                and int(record["mode"], 8) == 0o755):
            selected.add(path)
    if not selected:
        raise ValueError("MTREE has no eligible aeternity runtime directories")
    return sorted(selected)


def installed_dirs(db, version):
    record = db / "local" / f"{PACKAGE}-{version}"
    sections = (record / "desc").read_text().strip().split("\n\n")
    if f"%NAME%\n{PACKAGE}" not in sections or f"%VERSION%\n{version}" not in sections:
        raise ValueError(f"installed package identity differs in {record}/desc")
    with (record / "mtree").open("rb") as raw:
        compressed = raw.read(2) == b"\x1f\x8b"
        raw.seek(0)
        if compressed:
            with gzip.GzipFile(fileobj=raw) as stream:
                return expected_dirs(os.fsdecode(line) for line in stream)
        return expected_dirs(os.fsdecode(line) for line in raw)


def inspect_dir(rootfd, path, apply):
    """Open every component relative to a pinned, trusted directory descriptor."""
    fd = os.dup(rootfd)
    try:
        for component in path.parts:
            parent = os.fstat(fd)
            if parent.st_uid != 0 or parent.st_mode & 0o022:
                return "skip", "parent is not root-owned or is group/other writable"
            try:
                child = os.open(component, DIR_FLAGS, dir_fd=fd)
            except OSError as exc:
                if exc.errno in (errno.ENOENT, errno.ENOTDIR, errno.ELOOP, errno.EACCES):
                    return "skip", exc.strerror
                raise
            os.close(fd)
            fd = child
        info = os.fstat(fd)
        mode = stat.S_IMODE(info.st_mode)
        if (info.st_uid, info.st_gid) != (0, 0):
            return "skip", f"local owner {info.st_uid}:{info.st_gid}"
        if mode == 0o755:
            return "ok", ""
        if mode != 0o700:
            return "skip", f"custom local mode {mode:04o}"
        if apply:
            os.fchmod(fd, 0o755)
            return "restored", "0700 -> 0755"
        return "would restore", "0700 -> 0755"
    finally:
        os.close(fd)


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    choice = cli.add_mutually_exclusive_group()
    choice.add_argument("--check", action="store_true", help="show eligible mismatches (default)")
    choice.add_argument("--apply", action="store_true", help="restore eligible 0700 directories to 0755")
    args = cli.parse_args()
    if args.apply and os.geteuid() != 0:
        cli.error("--apply requires root")
    db = Path(subprocess.check_output(["/usr/bin/pacman-conf", "DBPath"], text=True).strip())
    root = Path(subprocess.check_output(["/usr/bin/pacman-conf", "RootDir"], text=True).strip())
    if not db.is_absolute() or root != Path("/"):
        raise ValueError("expected a live-system pacman configuration with absolute DBPath and RootDir=/")
    if (db / "db.lck").exists():
        raise ValueError("pacman transaction in progress (db.lck present)")
    name, version = subprocess.check_output(["/usr/bin/pacman", "-Q", PACKAGE], text=True).split()
    if name != PACKAGE or "/" in version:
        raise ValueError("unexpected pacman package identity")
    dirs = installed_dirs(db, version)
    fd = os.open(root, DIR_FLAGS)
    counts = {}
    try:
        for path in dirs:
            result, detail = inspect_dir(fd, path, args.apply)
            counts[result] = counts.get(result, 0) + 1
            if result != "ok":
                print(f"{result}: /{path} ({detail})")
    finally:
        os.close(fd)
    print(f"{PACKAGE} {version}: " + ", ".join(f"{n} {key}" for key, n in sorted(counts.items())))


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, EOFError, KeyError, subprocess.CalledProcessError) as exc:
        sys.exit(f"runtime directory check: {exc}")

#!/usr/bin/env python3
"""Check the selected relx release and service access inside a pacman archive."""

import argparse
import json
from pathlib import Path, PurePosixPath
import re
import subprocess
import sys
import tarfile

ROOT = PurePosixPath("opt/aeternity")
RELEASES = ROOT / "releases"
PKG_DIR = Path(__file__).resolve().parents[1] / "priv/pkg"
START = RELEASES / "start_erl.data"
REPLAY_FILE = ROOT / "data/aecore/.pre_iris_map_ordering.json"
NATIVE_SUFFIX = re.compile(r"\.so(?:\.[0-9]+)*\Z")


def service_can(member, bit):
    shift = 6 if member.uname == "aeternity" else 3 if member.gname == "aeternity" else 0
    return ((member.mode >> shift) & bit) == bit


def resolve_file(members, path, priv=None):
    """Resolve hardlinks and optional priv-local relative library symlinks."""
    seen = set()
    while path not in seen and ".." not in path.parts and path.is_relative_to(ROOT):
        seen.add(path)
        if any(parent in members and not members[parent].isdir() for parent in path.parents):
            break
        member = members.get(path)
        if member is None or member.isfile():
            return member
        target = PurePosixPath(member.linkname)
        if member.islnk():
            # Tar hardlink names are relative to the root of the archive.
            path = target
        elif member.issym() and priv is not None and path.is_relative_to(priv) and not target.is_absolute():
            # Walk relative components in order. A directory link before ".."
            # could leave priv even when the lexically collapsed path looks safe.
            path = path.parent
            for component in target.parts:
                if path in members and not members[path].isdir():
                    return None
                if component == "..":
                    if path == priv:
                        return None
                    if path not in members and not any(p.is_relative_to(path) for p in members):
                        return None
                    path = path.parent
                else:
                    path = path / component
        else:
            break
    return None


def check_pkginfo(pkginfo, pkg_version):
    revision = (PKG_DIR / "arch-pkgrel").read_text(encoding="ascii").strip()
    if not re.fullmatch(r"[1-9][0-9]*", revision):
        raise ValueError("priv/pkg/arch-pkgrel must contain a positive integer")

    fields = {}
    for line in pkginfo.decode("utf-8").splitlines():
        key, sep, value = line.partition("=")
        key = key.strip()
        if sep and key in {"pkgname", "pkgver"}:
            if key in fields:
                raise ValueError(f"duplicate .PKGINFO field {key}")
            fields[key] = value.strip()
    if fields.get("pkgname") != "aeternity":
        raise ValueError("expected pkgname = aeternity in .PKGINFO")
    version = fields.get("pkgver", "")
    upstream, _, release = version.rpartition("-")
    if not upstream or "-" in upstream or release != revision:
        raise ValueError(f".PKGINFO pkgver {version!r} must have package revision {revision}")
    if pkg_version is not None:
        # Match rebar3_pkg's arch_pkgver/1 for the raw project version.
        normalized = re.sub(r"[-:/ \t\n]", "_", pkg_version)
        if upstream != normalized:
            raise ValueError(f".PKGINFO pkgver {version!r}, expected {normalized}-{revision}")


def check_scriptlet(scriptlet):
    if not re.search(rb"(?m)^[ \t]*post_install\s*\(\s*\)\s*\{", scriptlet):
        raise ValueError(".INSTALL lacks post_install (check the rebar3_pkg version)")
    definitions = list(re.finditer(rb"(?m)^[ \t]*post_upgrade\s*\(\s*\)\s*\{", scriptlet))
    if len(definitions) != 1:
        raise ValueError(".INSTALL must define exactly one post_upgrade callback")
    hook = (PKG_DIR / "postinst.d/assets/ensure-pre-iris-map-ordering.sh").read_bytes()
    # The FPM pacman template prefixes the unmodified hook with ':' and
    # inserts a newline before its closing brace. Other callbacks can follow.
    body = scriptlet[definitions[0].end():]
    expected = rb"[ \t]*\n[ \t]*:[ \t]*\n" + re.escape(hook) + rb"\n\}(?:\n|\Z)"
    if not re.match(expected, body):
        raise ValueError(".INSTALL post_upgrade differs from the project replay hook")


def check_tar(stream, expected, pkg_version=None):
    selected = None
    metadata = {}
    members = {}
    required = []
    native_files = {}
    expected_nifs = {"emcl": "emcl_nif.so", "rocksdb": "liberocksdb.so"}
    apps_seen = set()
    release_trees = set()
    with tarfile.open(fileobj=stream, mode="r|*") as archive:
        for member in archive:
            path = PurePosixPath(member.name)
            if path in (PurePosixPath(".INSTALL"), PurePosixPath(".PKGINFO")):
                if path.name in metadata or not member.isfile():
                    raise ValueError(f"duplicate or invalid {path}")
                metadata[path.name] = archive.extractfile(member).read()
                continue
            if path not in ROOT.parents and not path.is_relative_to(ROOT):
                continue
            members[path] = member
            parts = path.relative_to(ROOT).parts if path.is_relative_to(ROOT) else ()
            if len(parts) >= 2 and parts[0] == "lib":
                app = parts[1].split("-", 1)[0]
                if app in expected_nifs:
                    apps_seen.add(app)
                    priv = ROOT / "lib" / parts[1] / "priv"
                    native_files[priv / expected_nifs[app]] = priv
            # Check packaged runtime trees, ignoring packaging-only directories.
            runtime = (not parts or parts[0] in {"bin", "lib", "data", "releases"}
                       or parts[0].startswith("erts-"))
            if runtime and member.isdir() and not service_can(member, 1):
                raise ValueError(f"service cannot traverse /{path} (mode {member.mode:04o})")
            if path == REPLAY_FILE:
                if not member.isfile() or not service_can(member, 4):
                    raise ValueError(f"unreadable packaged replay file /{path}")
                ordering = json.load(archive.extractfile(member))
                if not isinstance(ordering, dict) or not ordering:
                    raise ValueError(f"empty or invalid replay table in /{path}")
            elif path == START:
                if not member.isfile() or not service_can(member, 4) or member.size > 1024:
                    raise ValueError(f"unreadable or invalid /{START}")
                fields = archive.extractfile(member).read().decode("utf-8").split()
                if len(fields) != 2 or any(v in {".", ".."} or "/" in v for v in fields):
                    raise ValueError(f"expected ERTS and release versions in /{START}")
                selected = fields
            elif (len(parts) == 4 and parts[0] == "lib" and parts[2] == "ebin"
                  and path.suffix in {".beam", ".app", ".appup"}):
                required.append((path, 4))
            elif (len(parts) >= 4 and parts[0] == "lib" and parts[2] == "priv"
                  and not member.isdir() and NATIVE_SUFFIX.search(path.name)):
                native_files[path] = ROOT / "lib" / parts[1] / "priv"
            elif len(parts) == 3 and parts[0] == "releases":
                if path.name == "vm.args" or path.suffix == ".rel" or path.name == "start.boot":
                    release_trees.add(parts[1])
    if selected is None:
        raise ValueError(f"missing /{START}")
    for name in (".PKGINFO", ".INSTALL"):
        if name not in metadata:
            raise ValueError(f"missing {name}")
    check_pkginfo(metadata[".PKGINFO"], pkg_version)
    check_scriptlet(metadata[".INSTALL"])
    erts, release = selected
    if expected is not None and release != expected:
        raise ValueError(f"start_erl.data selects {release}, expected {expected}")
    stale = release_trees - {release}
    if stale:
        raise ValueError("extra relx release(s) in archive: " + ", ".join(sorted(stale)))
    erts_bin = ROOT / f"erts-{erts}" / "bin"
    required.extend([(RELEASES / release / "vm.args", 4), (ROOT / "bin/aeternity", 5),
                     (REPLAY_FILE, 4), (ROOT / "postinst.d/assets/ensure-pre-iris-map-ordering.sh", 4),
                     (erts_bin / "erlexec", 1), (erts_bin / "beam.smp", 1)])
    for path, bit in required:
        member = resolve_file(members, path)
        if member is None or not service_can(member, bit):
            raise ValueError(f"missing or inaccessible release file /{path}")
        if bit & 1 and member.size == 0:
            raise ValueError(f"empty runtime executable /{path}")
    for app in expected_nifs.keys() - apps_seen:
        raise ValueError(f"missing packaged lib/{app}-*/priv/{expected_nifs[app]}")
    for path, priv in native_files.items():
        member = resolve_file(members, path, priv)
        if member is None or not service_can(member, 4) or member.size == 0:
            raise ValueError(f"missing, empty or unreadable packaged native library /{path}")
    return erts, release


def verify(package, expected=None, pkg_version=None):
    with package.open("rb") as raw:
        if raw.read(4) != bytes.fromhex("28 b5 2f fd"):
            raw.seek(0)
            return check_tar(raw, expected, pkg_version)
    with subprocess.Popen(["zstd", "-qdc", "--", str(package)], stdout=subprocess.PIPE) as decoder:
        with decoder.stdout as stream:
            result = check_tar(stream, expected, pkg_version)
            # Consume trailing tar padding so zstd can verify its frame checksum.
            while stream.read(1024 * 1024):
                pass
        if decoder.wait() != 0:
            raise ValueError("zstd failed to decompress the package")
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("package", type=Path, help="pacman package file")
    parser.add_argument("--release", help="expected full relx version from the build")
    parser.add_argument("--pkg-version", help="raw project package version passed to the build")
    args = parser.parse_args()
    if not args.package.is_file():
        parser.exit(1, f"expected a package file: {args.package}\n")
    try:
        erts, release = verify(args.package, args.release, args.pkg_version)
    except (OSError, tarfile.TarError, ValueError) as exc:
        parser.exit(1, f"package check failed: {exc}\n")
    print(f"{args.package}: relx {release}, ERTS {erts}, metadata, upgrade hook and runtime paths checked")


if __name__ == "__main__":
    main()

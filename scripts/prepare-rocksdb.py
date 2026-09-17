#!/usr/bin/env python3
"""Apply the narrow compatibility fixes required by the pinned RocksDB.

Run after dependency/submodule fetching and before its native compile hook.
Never check the resulting _build changes into the Aeternity repository.
"""

import argparse
from pathlib import Path
import re

HEADERS = (
    "db/blob/blob_file_meta.h",
    "include/rocksdb/trace_record.h",
    "include/rocksdb/trace_record_result.h",
)


def prepare(binding: Path, policy: str = "3.5") -> list[Path]:
    if not re.fullmatch(r"[0-9]+\.[0-9]+(?:\.[0-9]+)?", policy):
        raise ValueError(f"invalid CMake policy version: {policy!r}")
    changes = []
    pending = []
    # Validate every header before writing anything. Missing files signal a
    # changed dependency layout, not a successful no-op.
    for name in HEADERS:
        path = binding / "deps/rocksdb" / name
        text = path.read_text()
        if re.search(r"^\s*#\s*include\s*[<\"](?:cstdint|stdint.h)[>\"]", text, re.M):
            continue
        match = re.search(r"^\s*#\s*include\b", text, re.M)
        if not match:
            raise ValueError(f"no include block in {path}")
        pos = match.start()
        pending.append((path, text[:pos] + "#include <cstdint>\n" + text[pos:]))

    # The environment initialises NEW CMake trees only. Update stale caches
    # within this dependency without deleting object files or unrelated builds.
    for path in sorted(binding.rglob("CMakeCache.txt")):
        text = path.read_text()
        pattern = r"^CMAKE_POLICY_VERSION_MINIMUM:[^=\n]*=.*$"
        match = re.search(pattern, text, re.M)
        value = f"CMAKE_POLICY_VERSION_MINIMUM:STRING={policy}"
        if match:
            old = match.group().split("=", 1)[1]
            if re.fullmatch(r"[0-9]+(?:\.[0-9]+)+", old):
                if tuple(map(int, old.split("."))) >= tuple(map(int, policy.split("."))):
                    continue
            updated = re.sub(pattern, value, text, flags=re.M)
        else:
            updated = text.rstrip("\n") + "\n" + value + "\n"
        pending.append((path, updated))

    for path, text in pending:
        path.write_text(text)
        changes.append(path)
    return changes


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binding", type=Path, help="erlang-rocksdb dependency directory")
    parser.add_argument("--policy", default="3.5")
    args = parser.parse_args()
    try:
        for path in prepare(args.binding.resolve(), args.policy):
            print(f"Updated {path}")
    except (OSError, ValueError) as exc:
        parser.exit(1, f"RocksDB preparation failed: {exc}\n")


if __name__ == "__main__":
    main()

#!/usr/bin/env bash
# Build the pinned source release; run as your normal user, never with sudo.
set -euo pipefail

root=$(CDPATH= cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
cd "$root"
profile=${AETERNITY_BUILD_PROFILE:-prod}
case "$profile" in
    default|prod) ;;
    *) echo 'AETERNITY_BUILD_PROFILE must be default or prod' >&2; exit 2 ;;
esac
action=${1:-release}
if (($#)); then shift; fi
case "$action" in
    compile|release|package) ;;
    *) echo 'Usage: scripts/build-arch.sh [compile|release|package] [rebar options]' >&2; exit 2 ;;
esac
export CMAKE_POLICY_VERSION_MINIMUM=${CMAKE_POLICY_VERSION_MINIMUM:-3.5}

# get-deps fetches the dependency tree without running its native compile hook.
./rebar3 as "$profile" get-deps
binding="$root/_build/$profile/lib/rocksdb"
if [[ ! -d "$binding" ]]; then
    echo "Missing dependency directory: $binding" >&2
    exit 1
fi
if [[ ! -f "$binding/deps/rocksdb/include/rocksdb/trace_record.h" ]]; then
    # Initialise the existing pinned submodule; never select a newer revision.
    if [[ -f "$binding/.gitmodules" ]]; then
        git -C "$binding" submodule update --init --recursive
    fi
fi
python3 "$root/scripts/prepare-rocksdb.py" "$binding" \
    --policy "$CMAKE_POLICY_VERSION_MINIMUM"

case "$action" in
    package)
        command -v fpm >/dev/null
        exec ./rebar3 as "$profile" pkg gen --target arch --fpm "$@"
        ;;
    *) exec ./rebar3 as "$profile" "$action" "$@" ;;
esac

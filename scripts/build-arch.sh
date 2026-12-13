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

rebar3_cmd=${REBAR3:-./rebar3}

# get-deps fetches the dependency tree without running its native compile hook.
"$rebar3_cmd" as "$profile" get-deps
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

# A separate default profile can have its own native dependency caches.
default_binding="$root/_build/default/lib/rocksdb"
default_source="$default_binding/deps/rocksdb"
if [[ ! "$default_binding" -ef "$binding" &&
      -f "$default_source/include/rocksdb/trace_record.h" &&
      -f "$default_source/include/rocksdb/trace_record_result.h" &&
      -f "$default_source/db/blob/blob_file_meta.h" ]]; then
    python3 "$root/scripts/prepare-rocksdb.py" "$default_binding" \
        --policy "$CMAKE_POLICY_VERSION_MINIMUM"
fi

# Rebar may reuse the BEAM cache even when a dependency's native output is
# absent. For a clean Arch package, build it using the pinned binding's hooks.
if [[ ${AE_ARCH_EBIN:-} == 1 && ! -s "$binding/priv/liberocksdb.so" ]]; then
    (
        cd -- "$binding"
        read -r -a configure_opts <<< "${ERLANG_ROCKSDB_OPTS:--DWITH_BUNDLE_LZ4=ON -DWITH_BUNDLE_SNAPPY=ON}"
        read -r -a build_opts <<< "${ERLANG_ROCKSDB_BUILDOPTS:-}"
        ./do_cmake.sh "${configure_opts[@]}"
        ./do_rocksdb.sh "${build_opts[@]}"
        if [[ ! -s priv/liberocksdb.so ]]; then
            echo "The native build did not produce $binding/priv/liberocksdb.so" >&2
            exit 1
        fi
    )
fi

case "$action" in
    package)
        command -v fpm >/dev/null
        pkgrel=$(<priv/pkg/arch-pkgrel)
        if [[ ! $pkgrel =~ ^[1-9][0-9]*$ ]]; then
            echo 'Expected a positive integer in priv/pkg/arch-pkgrel' >&2
            exit 1
        fi
        # rebar3_pkg supplies --after-install. FPM reads these Arch-only options
        # from the environment when it assembles the package from the release.
        upgrade_hook=priv/pkg/postinst.d/assets/ensure-pre-iris-map-ordering.sh
        export FPMOPTS="${FPMOPTS:+$FPMOPTS }--iteration $pkgrel --after-upgrade $upgrade_hook"
        exec "$rebar3_cmd" as "$profile" pkg gen --target arch --fpm "$@"
        ;;
    *) exec "$rebar3_cmd" as "$profile" "$action" "$@" ;;
esac

#!/usr/bin/env bash
# Smoke-test only the Erlang binding, in an isolated VM with no node data/config.
set -euo pipefail

root=$(realpath -e -- "${1:-/opt/aeternity}")
read -r erts rel extra <<< "$(cat -- "$root/releases/start_erl.data")"
[[ -z $extra && -n $erts && -n $rel && $erts != */* && $rel != */* ]]
bindir="$root/erts-$erts/bin"
rel_dir="$root/releases/$rel"
shopt -s nullglob
beams=("$root"/lib/rocksdb-*/ebin/rocksdb.beam)
if (( ${#beams[@]} != 1 )); then
    printf 'Expected one accessible rocksdb BEAM, found %d under %s/lib\n' "${#beams[@]}" "$root" >&2
    exit 1
fi
ebin=${beams[0]%/*}
nif="${ebin%/ebin}/priv/liberocksdb.so"
printf 'Binding: %s\nNative library: %s\n' "${beams[0]}" "$nif"
if [[ ! -f "$nif" || ! -r "$nif" || ! -s "$nif" ]]; then
    namei -l -- "$nif" >&2 || true
    echo 'Expected a readable, nonempty RocksDB NIF at the path above.' >&2
    exit 1
fi
boot="$rel_dir/no_dot_erlang"
[[ -r "$boot.boot" ]] || boot="$rel_dir/start_clean"
[[ -r "$boot.boot" ]] || { echo "Clean boot script unavailable in $rel_dir" >&2; exit 1; }

scratch=$(mktemp -d)
trap 'rm -rf -- "$scratch"' EXIT
mkdir "$scratch/run"
cd "$scratch/run"
export ROOTDIR="$root" BINDIR="$bindir" EMU=beam PROGNAME=erl HOME="$scratch"
unset ERL_LIBS ERL_FLAGS ERL_AFLAGS ERL_ZFLAGS
export ERL_CRASH_DUMP_SECONDS=0
if "$bindir/erlexec" +S 2 -noshell -noinput -boot "$boot" \
        -boot_var SYSTEM_LIB_DIR "$root/lib" -boot_var ERTS_LIB_DIR "$root/lib" \
        -pa "$ebin" -eval '
        io:format("code:which = ~p~npriv_dir = ~p~n", [code:which(rocksdb), code:priv_dir(rocksdb)]),
        case code:ensure_loaded(rocksdb) of
            {module, rocksdb} -> io:format("RocksDB NIF loaded.~n"), halt(0);
            Error -> io:format(standard_error, "RocksDB on_load failed: ~p~n", [Error]), halt(1)
        end.'; then
    exit 0
fi
echo 'Dynamic dependencies of the local RocksDB NIF:' >&2
ldd "$nif" >&2 || true
exit 1

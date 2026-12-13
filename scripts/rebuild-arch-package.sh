#!/usr/bin/env bash
# Build a distributable package from a fresh production release.
set -euo pipefail

if (( $# != 1 )) || [[ -z $1 ]]; then
    echo "Usage: scripts/rebuild-arch-package.sh PACKAGE_VERSION" >&2
    exit 2
fi
root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
cd "$root"
export AETERNITY_BUILD_PROFILE=prod
export AE_ARCH_EBIN=1
export REBAR3=${REBAR3:-rebar3}
command -v "$REBAR3" >/dev/null
command -v fpm >/dev/null
umask 022

release="$root/_build/prod/rel/aeternity"
out="$root/_build/pkg/arch"
mkdir -p -- "$(dirname -- "$release")" "$out"
exec 9>"$root/_build/prod/.arch-package.lock"
flock -n 9 || { echo "Another clean package build is running." >&2; exit 1; }

work=$(mktemp -d "$root/_build/prod/arch-rebuild.XXXXXXXX")
restore_on_failure() {
    local rc=$?
    if (( rc != 0 )); then
        printf 'Unpublished build files: %s\n' "$work" >&2
        if [[ -e "$work/previous-release" || -L "$work/previous-release" ]]; then
            if [[ -e "$release" || -L "$release" ]]; then
                mv -T -- "$release" "$work/incomplete-release" || return
            fi
            mv -T -- "$work/previous-release" "$release"
        fi
    fi
}
trap restore_on_failure EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
if [[ -e "$release" || -L "$release" ]]; then
    mv -T -- "$release" "$work/previous-release"
    printf 'Previous generated release saved at %s\n' "$work/previous-release"
fi

scripts/build-arch.sh release
# Prepare directories in the freshly assembled distribution. The release hook
# handles packaged Erlang code after each assembly, including the one in pkg gen.
chmod a+rx -- "$release"
for tree in "$release"/{bin,lib,releases,data,docs,plugins} "$release"/erts-*; do
    if [[ -d "$tree" && ! -L "$tree" ]]; then
        find -P "$tree" -type d -exec chmod a+rx -- {} +
    fi
done
full_version=$(awk 'NR == 1 {print $2}' "$release/releases/start_erl.data")
scripts/build-arch.sh package --version "$1" --out "$work/pkg"

shopt -s nullglob
packages=("$work"/pkg/arch/*.pkg.tar*)
if (( ${#packages[@]} != 1 )); then
    printf 'Expected one freshly generated package under %s/pkg/arch\n' "$work" >&2
    exit 1
fi
python3 scripts/verify-arch-release.py "${packages[0]}" --release "$full_version" --pkg-version "$1"
bash scripts/check-arch-rocksdb.sh "$release"
mv -fT -- "${packages[0]}" "$out/${packages[0]##*/}"
printf 'Checked package: %s/%s\n' "$out" "${packages[0]##*/}"

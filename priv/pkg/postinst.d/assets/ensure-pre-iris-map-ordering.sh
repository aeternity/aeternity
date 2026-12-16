#!/bin/sh
# Called by fresh-install setup and embedded in the Arch post_upgrade callback.
(
    set -eu
    name=.pre_iris_map_ordering.json
    src=${INSTALL_DIR:-/opt/aeternity}/data/aecore/$name
    dst=${VAR_DIR:-/var/lib/aeternity}/data/aecore/$name
    # The node owns its data directory. Create and verify the link as that user.
    runuser -u "${PKG_USER:-aeternity}" -g "${PKG_GROUP:-aeternity}" -- \
        /bin/sh -eu -s -- "$src" "$dst" <<'REPLAY_ASSET'
src=$1
dst=$2
fail() { printf 'aeternity: %s\n' "$*" >&2; exit 1; }
[ -f "$src" ] && [ -r "$src" ] && [ -s "$src" ] ||
    fail "missing, empty or unreadable packaged replay file: $src"
if [ ! -e "$dst" ] && [ ! -L "$dst" ]; then
    mkdir -p -- "${dst%/*}"
    ln -sT -- "$src" "$dst" || [ -e "$dst" ] || fail "cannot create $dst"
fi
if [ -L "$dst" ]; then
    [ "$dst" -ef "$src" ] || fail "conflicting replay symlink: $dst"
else
    [ -f "$dst" ] && cmp -s -- "$src" "$dst" ||
        fail "existing replay file differs or is unreadable: $dst"
fi
REPLAY_ASSET
)

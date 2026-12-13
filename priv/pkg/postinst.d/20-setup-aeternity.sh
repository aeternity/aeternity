#!/bin/sh
# Called by rebar3_pkg's FPM runner or the supplied Arch .install bridge.
set -eu
case "${1:-configure}" in configure) ;; *) exit 0 ;; esac
fail() { printf 'aeternity postinst: %s\n' "$*" >&2; exit 1; }
log() { printf 'aeternity postinst: %s\n' "$*"; }
[ "$(id -u)" -eq 0 ] || fail 'run as root through the package installer'

INSTALL_DIR=${INSTALL_DIR:-/opt/aeternity}
ETC_DIR=${ETC_DIR:-/etc/aeternity}
VAR_DIR=${VAR_DIR:-/var/lib/aeternity}
LOG_DIR=${LOG_DIR:-/var/log/aeternity}
PKG_USER=${PKG_USER:-aeternity}
PKG_GROUP=${PKG_GROUP:-aeternity}
CREATE_USER=${CREATE_USER:-true}
AUTO_START=${AUTO_START:-false}
SERVICE_NAME=${SERVICE_NAME:-aeternity}
# The supplied service is deliberately tied to these production locations.
# Customising paths also requires a matching service unit.
for value in "$INSTALL_DIR" "$ETC_DIR" "$VAR_DIR" "$LOG_DIR"; do
    case "$value" in /*) ;; *) fail "expected absolute path: $value" ;; esac
    case "$value" in *[!a-zA-Z0-9_./-]*) fail "unsupported path characters: $value" ;; esac
    [ "$value" != / ] || fail 'root directory is not a node path'
done
for value in "$PKG_USER" "$PKG_GROUP" "$SERVICE_NAME"; do
    case "$value" in ''|*[!a-zA-Z0-9_-]*) fail "invalid account/service name: $value" ;; esac
done
case "$CREATE_USER:$AUTO_START" in true:true|true:false|false:true|false:false) ;; *) fail 'boolean settings must be true or false' ;; esac
assets=$INSTALL_DIR/data/aecore
[ -s "$assets/.genesis/accounts.json" ] || fail "missing packaged genesis: $assets/.genesis/accounts.json"
[ -x "$INSTALL_DIR/bin/aeternity" ] || fail 'missing node executable'
found=false
for nif in "$INSTALL_DIR"/lib/emcl-*/priv/emcl_nif.so; do
    [ ! -s "$nif" ] || found=true
done
[ "$found" = true ] || fail 'release is missing emcl_nif.so; rebuild the package'

if ! getent group "$PKG_GROUP" >/dev/null; then
    [ "$CREATE_USER" = true ] || fail "missing group: $PKG_GROUP"
    groupadd --system "$PKG_GROUP"
fi
if ! getent passwd "$PKG_USER" >/dev/null; then
    [ "$CREATE_USER" = true ] || fail "missing user: $PKG_USER"
    useradd --system --gid "$PKG_GROUP" --home-dir "$VAR_DIR" \
        --no-create-home --shell /usr/bin/nologin "$PKG_USER"
fi
[ "$(id -u "$PKG_USER")" -ne 0 ] || fail 'refusing to run the node as UID 0'
# Existing accounts keep their UID, home and login settings. The unit specifies
# its group and HOME explicitly, so an old /home/aeternity home is harmless.
install -d -o root -g "$PKG_GROUP" -m 0750 "$ETC_DIR"
for dir in "$VAR_DIR" "$VAR_DIR/data" "$VAR_DIR/data/mnesia" \
           "$VAR_DIR/data/aecore" "$VAR_DIR/data/aecore/keys" "$LOG_DIR"; do
    [ ! -L "$dir" ] || fail "refusing to change ownership through state symlink: $dir"
    install -d -o "$PKG_USER" -g "$PKG_GROUP" -m 0750 "$dir"
done
# No recursive chown/chmod of an existing database or keys.
link_asset() {
    src=$assets/$1
    dst=$VAR_DIR/data/aecore/$1
    [ -e "$src" ] || return 0
    if [ -L "$dst" ]; then
        [ "$(readlink "$dst")" = "$src" ] || fail "conflicting asset symlink: $dst"
    elif [ -e "$dst" ]; then
        log "Preserving existing asset path: $dst"
    else
        ln -s "$src" "$dst"
    fi
}
for name in .genesis .minerva .fortuna .lima .ceres .arcus .salus \
            .block_whitelist.json .pre_iris_map_ordering_uat.json; do
    link_asset "$name"
done
/bin/sh "$INSTALL_DIR/postinst.d/assets/ensure-pre-iris-map-ordering.sh"
runuser -u "$PKG_USER" -g "$PKG_GROUP" -- test -r \
    "$VAR_DIR/data/aecore/.genesis/accounts.json" || fail 'genesis file is not readable by the node account'

config=$ETC_DIR/aeternity.yaml
if [ -L "$config" ]; then
    fail "configuration is a symlink; review it manually: $config"
elif [ -e "$config" ]; then
    log "Preserving existing configuration: $config"
else
    # Do not silently create new credentials/network settings over existing state.
    if [ -n "$(find "$VAR_DIR/data/mnesia" "$VAR_DIR/data/aecore/keys" -mindepth 1 -print -quit)" ] ||
       [ -e "$ETC_DIR/aeternity.config" ] || [ -e "$ETC_DIR/aeternity.json" ]; then
        fail "existing state or alternate configuration found; supply $config explicitly (no automatic conversion)"
    fi
    umask 027
    tmp=$(mktemp "$ETC_DIR/.aeternity.yaml.XXXXXX")
    trap 'rm -f "$tmp"' EXIT HUP INT TERM
    password=$(openssl rand -hex 32)
    cat >"$tmp" <<YAML
# Created once by the Aeternity package; preserved on upgrades.
fork_management:
  network_id: ae_mainnet
chain:
  persist: true
  db_path: '$VAR_DIR/data/mnesia'
keys:
  dir: '$VAR_DIR/data/aecore/keys'
  peer_password: '$password'
mining:
  autostart: false
YAML
    chown root:"$PKG_GROUP" "$tmp"
    chmod 0640 "$tmp"
    # A hard link creates the destination exclusively without overwriting a race.
    ln "$tmp" "$config" || fail "configuration appeared concurrently: $config"
    rm -f "$tmp"
    trap - EXIT HUP INT TERM
fi
runuser -u "$PKG_USER" -g "$PKG_GROUP" -- test -r "$config" || fail 'configuration is not readable by the service account'

# A package-specific drop-in also fixes the previously installed /etc unit,
# which would otherwise shadow the new vendor unit's corrected ExecStart.
unit_dir=${UNIT_CONFIG_DIR:-/etc/systemd/system}
case "$unit_dir" in /*) ;; *) fail 'UNIT_CONFIG_DIR must be absolute' ;; esac
source_dropin=$INSTALL_DIR/postinst.d/assets/20-aeternity-package.conf
target_dropin=$unit_dir/$SERVICE_NAME.service.d/20-aeternity-package.conf
[ -f "$source_dropin" ] || fail 'missing packaged service drop-in'
if [ -e "$target_dropin" ] || [ -L "$target_dropin" ]; then
    cmp -s "$source_dropin" "$target_dropin" ||
        fail "preserving modified drop-in; review manually: $target_dropin"
else
    install -Dm644 "$source_dropin" "$target_dropin"
fi

if [ -d /run/systemd/system ]; then
    systemctl daemon-reload
    if [ "$AUTO_START" = true ]; then
        systemctl enable --now "$SERVICE_NAME.service"
    fi
else
    log 'Systemd is not running; service activation deferred'
fi
log 'Provisioning complete; existing database, keys and configuration preserved'

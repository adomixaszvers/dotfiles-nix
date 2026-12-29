#!/usr/bin/env bash
usage() {
  cat <<EOF
Expose the OpenCode background service on the WireGuard address, by hand.

Usage:
  opencode-wg setup      set hostname/port (and optionally password) on the background
                         service, then start it. This restarts the service: clients
                         connected to it (TUI, apps, running sessions) are disconnected.
  opencode-wg pair       print a one-time pairing link + QR for that address
  opencode-wg reset      unset hostname/port/password and start the service again

Environment:
  OPENCODE_WG_IFACE   WireGuard interface           (default: wg0)
  OPENCODE_WG_HOST    address to listen on          (default: IPv4 address of the interface)
  OPENCODE_WG_PORT    port                          (default: 4096)
  OPENCODE_PASSWORD   password to set in 'setup'    (default: ask; empty keeps the generated one)
  OPENCODE_WG_DRYRUN  set to 1 to print the commands instead of running them

Authentication is HTTP Basic; the username is always "opencode".
EOF
}

die() {
  echo "opencode-wg: $*" >&2
  exit 1
}

iface=${OPENCODE_WG_IFACE:-wg0}
port=${OPENCODE_WG_PORT:-4096}
host=${OPENCODE_WG_HOST:-}
if [ -z "$host" ]; then
  host=$(ip -4 -o addr show "$iface" 2>/dev/null | awk '{print $4}' | cut -d/ -f1 | head -n1) || host=
fi

run() {
  if [ "${OPENCODE_WG_DRYRUN:-0}" = 1 ]; then
    printf '+'
    printf ' %q' "$@"
    printf '\n'
  else
    "$@"
  fi
}

need_host() {
  [ -n "$host" ] || die "no IPv4 address on $iface (is WireGuard up? set OPENCODE_WG_HOST)"
}

set_password() {
  local pw=$1
  local cfg_dir="${XDG_CONFIG_HOME:-$HOME/.config}/opencode"
  local cfg="$cfg_dir/service.json"
  if [ "${OPENCODE_WG_DRYRUN:-0}" = 1 ]; then
    printf '+ update password in %q\n' "$cfg"
    return
  fi
  (
    local tmp
    tmp=$(mktemp -d)
    trap 'rm -rf "$tmp"' EXIT
    chmod 700 "$tmp"
    local pwfile="$tmp/pw"
    local outfile="$tmp/service.json"
    printf '%s' "$pw" > "$pwfile"
    chmod 600 "$pwfile"
    mkdir -p "$cfg_dir"
    if [ -f "$cfg" ]; then
      jq --rawfile pw "$pwfile" '.password = $pw' "$cfg" > "$outfile"
    else
      jq -n --rawfile pw "$pwfile" '{password: $pw}' > "$outfile"
    fi
    chmod 600 "$outfile"
    mv "$outfile" "$cfg"
  )
}

cmd_setup() {
  need_host
  local pw=${OPENCODE_PASSWORD:-}
  if [ -z "$pw" ] && [ -t 0 ]; then
    read -rsp "Password for user 'opencode' (empty = keep the generated one): " pw
    echo
  fi
  echo "opencode-wg: configuring background service: $host:$port" >&2
  run opencode service set hostname "$host"
  run opencode service set port "$port"
  if [ -n "$pw" ]; then
    set_password "$pw"
  fi
  run opencode service start
  echo "opencode-wg: next: 'opencode-wg pair' (port $port on $iface must be open in the NixOS firewall)" >&2
}

cmd_pair() {
  need_host
  # The service itself listens on $host:$port now, so it is the one that mints the code.
  run opencode pair --url "http://$host:$port"
}

cmd_reset() {
  run opencode service unset hostname
  run opencode service unset port
  run opencode service unset password
  run opencode service start
}

case "${1:-}" in
  setup) cmd_setup ;;
  pair) cmd_pair ;;
  reset) cmd_reset ;;
  *)
    usage
    exit 2
    ;;
esac

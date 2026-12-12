#!/usr/bin/env bash
# Import the WireGuard client secrets (private keys, endpoints and the preshared
# keys shared with beelink) from the old sops-nix files into clan vars, keeping
# their values (nothing is regenerated).
#
# Run it where your gpg-agent can decrypt the old sops files (your Yubikey), from
# a checkout of this repository on the branch that defines the generators:
#
#   scripts/import-wireguard-secrets.sh --dry-run        # show what would happen
#   scripts/import-wireguard-secrets.sh                  # import everything
#   scripts/import-wireguard-secrets.sh --only adomo-t14 # only one machine
#
# Each source file is decrypted once into a shell variable and every value is
# piped straight into `clan vars set`: plaintext never touches the disk and
# nothing secret is printed. Each source file needs one decrypt, so expect one
# PIN/touch prompt per file (6 in total).
#
# Options:
#   --dry-run     list what would be imported, decrypt nothing
#   --only NAME   only this machine (repeatable), e.g. adomo-t14
#   --force       overwrite values that are already set
#   --verify      read every value back with `clan vars get` and compare SHA-256
#                 sums with the source (one more decrypt per value)
#   -h, --help    this text
#
# SOPS_PGP_FP selects the clan admin identity; it defaults to the admin PGP key
# from .sops.yaml. Set it to an empty string to use an age key instead.
set -euo pipefail
umask 077

script=$(realpath "${BASH_SOURCE[0]}")
cd "$(dirname "$script")/.."

# machine | var id (generator/file) | source sops file | jq path in the decrypted JSON
# The shared preshared keys are stored once and encrypted for beelink and the
# client; setting them through the client is enough.
entries=(
  'adomas-jatuzis-nixos|wireguard/private-key|nixos/work/secrets/wireguard.yaml|.wireguard.privateKey'
  'adomas-jatuzis-nixos|wireguard/endpoint|nixos/work/secrets/wireguard.yaml|.wireguard.endpoint'
  'adomas-jatuzis-nixos|wireguard-psk-work/psk|nixos/common-secrets/wireguard/work.yaml|.wireguard.presharedKeys.work'
  'adomo-t14|wireguard/private-key|nixos/t14/secrets/wireguard.yaml|.wireguard.privateKey'
  'adomo-t14|wireguard/endpoint|nixos/t14/secrets/wireguard.yaml|.wireguard.endpoint'
  'adomo-t14|wireguard-psk-t14/psk|nixos/common-secrets/wireguard/t14.yaml|.wireguard.presharedKeys.t14'
  'adomo-nixos|wireguard/private-key|nixos/asus-laptop/secrets/wireguard.yaml|.wireguard.privateKey'
  'adomo-nixos|wireguard-psk-laptop/psk|nixos/common-secrets/wireguard/laptop.yaml|.wireguard.presharedKeys.laptop'
)

die() {
  echo "error: $*" >&2
  exit 1
}

usage() {
  sed -n '2,/^set -euo/p' "$script" | sed '$d' | sed 's/^# \{0,1\}//'
}

# Keep the original arguments: parsing below shifts them away, and the re-exec
# inside the dev shell must get them back.
args=("$@")

dry_run=0
force=0
verify=0
only=()
while [ $# -gt 0 ]; do
  case $1 in
    --dry-run) dry_run=1 ;;
    --force) force=1 ;;
    --verify) verify=1 ;;
    --only)
      [ $# -ge 2 ] || die "--only needs a machine name"
      only+=("$2")
      shift
      ;;
    -h | --help)
      usage
      exit 0
      ;;
    *) die "unknown option: $1 (see --help)" ;;
  esac
  shift
done

# Re-run inside the dev shell: it provides clan and sops, and sets CLAN_NO_COMMIT
# in jj checkouts so clan leaves committing to you.
if [ -z "${CLAN_IMPORT_IN_SHELL:-}" ]; then
  export CLAN_IMPORT_IN_SHELL=1
  exec nix develop --command "$script" "${args[@]}"
fi

for tool in clan sops jq sha256sum; do
  command -v "$tool" > /dev/null || die "'$tool' not found (jq must be on your PATH)"
done

export SOPS_PGP_FP="${SOPS_PGP_FP-C120E76F97BBAB21F04B0B11F299EE66602E7FD1}"

selected() {
  local machine=$1 name
  [ ${#only[@]} -eq 0 ] && return 0
  for name in "${only[@]}"; do
    [ "$name" = "$machine" ] && return 0
  done
  return 1
}

declare -A listing # machine -> `clan vars list` output
var_is_set() {
  local machine=$1 id=$2
  [ -n "${listing[$machine]+x}" ] || listing[$machine]=$(clan vars list "$machine")
  grep -q "^${id}: " <<< "${listing[$machine]}" || die "'$id' is not defined for $machine: are you on the branch with the generators?"
  ! grep -qxF "${id}: <not set>" <<< "${listing[$machine]}"
}

todo=()
for entry in "${entries[@]}"; do
  IFS='|' read -r machine id source _ <<< "$entry"
  selected "$machine" || continue
  [ -f "$source" ] || die "source file missing: $source"
  if var_is_set "$machine" "$id" && [ "$force" = 0 ]; then
    echo "skip   $machine $id (already set; use --force to overwrite)"
    continue
  fi
  echo "import $machine $id  <-  $source"
  todo+=("$entry")
done

if [ ${#todo[@]} -eq 0 ]; then
  echo "nothing to do"
  exit 0
fi
if [ "$dry_run" = 1 ]; then
  echo "dry run: ${#todo[@]} value(s) would be imported"
  exit 0
fi

# Decrypt every needed source file once, keep it in memory only.
declare -A json # source -> decrypted JSON text
for entry in "${todo[@]}"; do
  IFS='|' read -r _ _ source _ <<< "$entry"
  [ -n "${json[$source]+x}" ] || json[$source]=$(sops --decrypt --output-type json "$source")
done

# Write the exact bytes sops-nix would have deployed for this secret.
emit() {
  printf '%s' "${json[$1]}" | jq -j -e "$2"
}

sha() { sha256sum | cut -d' ' -f1; }

failed=0
for entry in "${todo[@]}"; do
  IFS='|' read -r machine id source path <<< "$entry"

  size=$(emit "$source" "$path" | wc -c) || die "could not read $id from $source ($path)"
  [ "$size" -gt 0 ] || die "$id is empty in $source"
  want=$(emit "$source" "$path" | sha)

  emit "$source" "$path" | clan vars set "$machine" "$id"

  if [ "$verify" = 1 ]; then
    got=$(clan vars get "$machine" "$id" | sha)
    if [ "$got" = "$want" ]; then
      echo "ok     $machine $id (${size} bytes, verified)"
    else
      echo "FAILED $machine $id: stored value differs from the source" >&2
      failed=1
    fi
  else
    echo "set    $machine $id (${size} bytes)"
  fi
done

[ "$failed" = 0 ] || die "verification failed, do NOT deploy"

cat << 'EOF'

Done. The encrypted values are now in vars/.
Next:
  1. review the new files:        jj st   (or git status)
  2. commit them, e.g.:           jj describe -m "vars: import WireGuard client secrets"
  3. build to confirm:            nh os build .#<host>
EOF

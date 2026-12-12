#!/usr/bin/env bash
# Import beelink's secrets from the old sops-nix files into clan vars, keeping
# their values (nothing is regenerated).
#
# Run it on a machine whose gpg-agent can decrypt the old sops files (your
# Yubikey), from a checkout of this repository on the branch that defines the
# generators:
#
#   scripts/import-beelink-secrets.sh --dry-run          # show what would happen
#   scripts/import-beelink-secrets.sh                    # import everything
#   scripts/import-beelink-secrets.sh --only passwords   # only one generator
#
# Each source file is decrypted once into a shell variable and every value is
# piped straight into `clan vars set`: plaintext never touches the disk, and
# nothing secret (values or hashes) is printed. After setting the password
# hashes the script reads them back with `clan vars get` and compares SHA-256
# sums with the source, so a wrong value is caught before it can lock you out.
#
# Every decrypt can ask for your PIN/touch: one per source file (11 in total)
# plus one per verified value (2 by default).
#
# Options:
#   --dry-run     list what would be imported, decrypt nothing
#   --only NAME   only this generator (repeatable), e.g. nixbot, wireguard
#   --force       overwrite values that are already set
#   --verify-all  read back and compare every value, not just the passwords
#                 (one more decrypt, so one more PIN prompt, per value)
#   --no-verify   skip the read-back check entirely
#   -h, --help    this text
#
# SOPS_PGP_FP selects the clan admin identity; it defaults to the admin PGP key
# from .sops.yaml. Set it to an empty string to use an age key instead.
set -euo pipefail
umask 077

machine=beelink
script=$(realpath "${BASH_SOURCE[0]}")
cd "$(dirname "$script")/.."

# generator/file | source sops file | jq path inside the decrypted JSON
# (or @binary for a sops "binary" file)
entries=(
  'nixbot/token|nixos/beelink/secrets/nixbot.yaml|.nixbot.token'
  'nixbot/oauth-secret|nixos/beelink/secrets/nixbot.yaml|.nixbot["oauth-secret"]'
  'harmonia/signing-key|nixos/beelink/secrets/harmonia.secret|@binary'
  'forgejo-runner/token|nixos/beelink/secrets/forgejo-runner.yaml|.["forgejo-runner"].token'
  'acme/namesilo-api-key|nixos/common-secrets/acme.yaml|.acme.namesiloApiKey'
  'wireguard/private-key|nixos/beelink/secrets/wireguard.yaml|.wireguard.privateKey'
  'wireguard/psk-telefonas|nixos/common-secrets/wireguard.yaml|.wireguard.presharedKeys.telefonas'
  'wireguard/psk-rutosKompas|nixos/common-secrets/wireguard.yaml|.wireguard.presharedKeys.rutosKompas'
  'wireguard/psk-samsung|nixos/common-secrets/wireguard.yaml|.wireguard.presharedKeys.samsung'
  'wireguard/psk-rycioKompas|nixos/common-secrets/wireguard.yaml|.wireguard.presharedKeys.rycioKompas'
  'wireguard/psk-steamdeck|nixos/common-secrets/wireguard.yaml|.wireguard.presharedKeys.steamdeck'
  'wireguard/psk-pc|nixos/common-secrets/wireguard/pc.yaml|.wireguard.presharedKeys.pc'
  'wireguard/psk-work|nixos/common-secrets/wireguard/work.yaml|.wireguard.presharedKeys.work'
  'wireguard/psk-laptop|nixos/common-secrets/wireguard/laptop.yaml|.wireguard.presharedKeys.laptop'
  'wireguard/psk-t14|nixos/common-secrets/wireguard/t14.yaml|.wireguard.presharedKeys.t14'
  'passwords/adomas|nixos/beelink/secrets/passwords.yaml|.adomas.password'
  'passwords/root|nixos/beelink/secrets/passwords.yaml|.root.password'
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
verify=passwords # passwords | all | none
only=()
while [ $# -gt 0 ]; do
  case $1 in
    --dry-run) dry_run=1 ;;
    --force) force=1 ;;
    --verify-all) verify=all ;;
    --no-verify) verify=none ;;
    --only)
      [ $# -ge 2 ] || die "--only needs a generator name"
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

# Re-run inside the dev shell: it provides clan, sops and sets CLAN_NO_COMMIT in
# jj checkouts so clan leaves committing to you.
if [ -z "${CLAN_IMPORT_IN_SHELL:-}" ]; then
  export CLAN_IMPORT_IN_SHELL=1
  exec nix develop --command "$script" "${args[@]}"
fi

for tool in clan sops jq sha256sum base64; do
  command -v "$tool" > /dev/null || die "'$tool' not found (jq must be on your PATH)"
done

export SOPS_PGP_FP="${SOPS_PGP_FP-C120E76F97BBAB21F04B0B11F299EE66602E7FD1}"

selected() {
  local gen=${1%%/*} name
  [ ${#only[@]} -eq 0 ] && return 0
  for name in "${only[@]}"; do
    [ "$name" = "$gen" ] && return 0
  done
  return 1
}

listing=$(clan vars list "$machine")

# Returns 0 if the var exists in the config, and sets var_is_set accordingly.
var_state() {
  local id=$1
  grep -q "^${id}: " <<< "$listing" || die "'$id' is not defined for $machine: are you on the branch with the generators?"
  if grep -qxF "${id}: <not set>" <<< "$listing"; then
    var_is_set=0
  else
    var_is_set=1
  fi
}

todo=()
for entry in "${entries[@]}"; do
  IFS='|' read -r id source path <<< "$entry"
  selected "$id" || continue
  [ -f "$source" ] || die "source file missing: $source"
  var_state "$id"
  if [ "$var_is_set" = 1 ] && [ "$force" = 0 ]; then
    echo "skip   $id (already set; use --force to overwrite)"
    continue
  fi
  echo "import $id  <-  $source"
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
declare -A json  # source -> decrypted JSON text
declare -A blob  # source -> base64 of a decrypted binary file
for entry in "${todo[@]}"; do
  IFS='|' read -r _ source path <<< "$entry"
  if [ "$path" = "@binary" ]; then
    [ -n "${blob[$source]+x}" ] || blob[$source]=$(sops --decrypt --input-type binary --output-type binary "$source" | base64 -w0)
  else
    [ -n "${json[$source]+x}" ] || json[$source]=$(sops --decrypt --output-type json "$source")
  fi
done

# Write the exact bytes sops-nix would have deployed for this secret.
emit() {
  local source=$1 path=$2
  if [ "$path" = "@binary" ]; then
    printf '%s' "${blob[$source]}" | base64 -d
  else
    printf '%s' "${json[$source]}" | jq -j -e "$path"
  fi
}

sha() { sha256sum | cut -d' ' -f1; }

failed=0
for entry in "${todo[@]}"; do
  IFS='|' read -r id source path <<< "$entry"

  size=$(emit "$source" "$path" | wc -c) || die "could not read $id from $source ($path)"
  [ "$size" -gt 0 ] || die "$id is empty in $source"
  want=$(emit "$source" "$path" | sha)

  emit "$source" "$path" | clan vars set "$machine" "$id"

  if [ "$verify" = all ] || { [ "$verify" = passwords ] && [ "${id%%/*}" = passwords ]; }; then
    got=$(clan vars get "$machine" "$id" | sha)
    if [ "$got" = "$want" ]; then
      echo "ok     $id (${size} bytes, verified)"
    else
      echo "FAILED $id: stored value differs from the source" >&2
      failed=1
    fi
  else
    echo "set    $id (${size} bytes, not verified)"
  fi
done

[ "$failed" = 0 ] || die "verification failed, do NOT deploy"

cat << 'EOF'

Done. The encrypted values are now in vars/ (and sops/ is unchanged).
Next:
  1. review the new files:        jj st   (or git status)
  2. commit them, e.g.:           jj describe -m "vars: import beelink secrets"
  3. build to confirm:            nh os build .#beelink
  4. push, then switch beelink.
The old sops files are left in place; delete them after beelink runs fine.
EOF

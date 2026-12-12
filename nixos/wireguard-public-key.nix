# The WireGuard public key of a clan machine, read from its wireguard-public var.
#   let publicKey = import ../wireguard-public-key.nix { inherit config lib; }; in publicKey "adomo-t14"
{ config, lib }:
machine:
lib.trim (
  builtins.readFile (
    config.clan.core.settings.directory
    + "/vars/per-machine/${machine}/wireguard-public/public-key/value"
  )
)

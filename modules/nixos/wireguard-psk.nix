{
  flake.nixosModules.wireguard-psk =
    { config, lib, ... }:
    let
      inherit (lib) mkOption types;
    in
    {
      options.custom.wireguardPsks = mkOption {
        type = types.listOf types.str;
        default = [ ];
        example = [ "work" ];
        description = ''
          WireGuard peers whose preshared key is shared between beelink and the
          peer. Both machines list the same name, and clan stores one encrypted
          value for both (vars generator `wireguard-psk-<name>`, file `psk`).
        '';
      };

      config = {
        clan.core.vars.generators = lib.listToAttrs (
          map (
            peer:
            lib.nameValuePair "wireguard-psk-${peer}" {
              share = true;
              prompts.psk = {
                description = "WireGuard preshared key shared by beelink and ${peer}";
                type = "hidden";
                persist = true;
              };
            }
          ) config.custom.wireguardPsks
        );
        custom.importedVars = map (peer: "wireguard-psk-${peer}") config.custom.wireguardPsks;
      };
    };
}

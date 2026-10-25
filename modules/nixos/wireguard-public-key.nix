{
  flake.nixosModules.wireguard-public-key =
    # config.custom.wireguardPublicKeys.<clan machine>: the WireGuard public key of every clan
    # machine that has a wireguard-public var.
    { config, lib, ... }:
    let
      perMachine = config.clan.core.settings.directory + "/vars/per-machine";
      keyFile = machine: perMachine + "/${machine}/wireguard-public/public-key/value";
    in
    {
      options.custom.wireguardPublicKeys = lib.mkOption {
        type = lib.types.attrsOf lib.types.str;
        readOnly = true;
        description = "WireGuard public key per clan machine (machines without the var are absent).";
      };

      config.custom.wireguardPublicKeys = lib.pipe perMachine [
        builtins.readDir
        builtins.attrNames
        (lib.filter (machine: builtins.pathExists (keyFile machine)))
        (map (machine: lib.nameValuePair machine (lib.trim (builtins.readFile (keyFile machine)))))
        lib.listToAttrs
      ];
    };
}

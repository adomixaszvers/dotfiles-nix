{
  flake.nixosModules.zerotier-hosts =
    { config, lib, ... }:
    let
      directory = config.clan.core.settings.directory;
      instance = "beastade";
      # clan machine name -> short name used as <name>.zt
      # (values are kept stable across machine renames)
      machines = {
        adomas-jatuzis-nixos = "work";
        athena = "t14";
        dionysus = "pc";
        hermes = "beelink";
      };
      # Public var written by the clan zerotier service.
      addressOf =
        machine:
        lib.trim (
          builtins.readFile (directory + "/vars/shared/zerotier-ip-${machine}-${instance}/ip/value")
        );
    in
    {
      networking.hosts = lib.mapAttrs' (
        machine: short: lib.nameValuePair (addressOf machine) [ "${short}.zt" ]
      ) machines;
    };
}

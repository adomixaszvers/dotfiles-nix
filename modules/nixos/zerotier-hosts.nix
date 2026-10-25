{
  flake.nixosModules.zerotier-hosts =
    { config, lib, ... }:
    let
      directory = config.clan.core.settings.directory;
      instance = "beastade";
      # clan machine name -> short name used as <name>.zt
      machines = {
        adomas-jatuzis-nixos = "work";
        pc = "pc";
        t14 = "t14";
        beelink = "beelink";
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

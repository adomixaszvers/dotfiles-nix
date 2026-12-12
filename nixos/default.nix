{ inputs, ... }:
{
  flake.clan = {
    specialArgs = {
      inherit inputs;
    };
    meta = {
      name = "beastade";
      domain = "beastade.top";
    };
    inventory.machines = {
      adomas-jatuzis-nixos.tags = [ "workstation" ];
      adomo-nixos.tags = [ "workstation" ];
      adomo-pc-nixos.tags = [ "workstation" ];
      adomo-t14.tags = [ "workstation" ];
    };
    inventory.instances = {
      # Private ZeroTier network: beelink is the controller (admits members),
      # the laptops/desktop join as peers. The network id is a public var.
      beastade = {
        module = {
          name = "zerotier";
          input = "clan-core";
        };
        roles.controller.machines.beelink = { };
        roles.peer.machines = {
          adomas-jatuzis-nixos = { };
          adomo-pc-nixos = { };
          adomo-t14 = { };
        };
      };
      # Let workstations opt into the clan cache for clan-cli / clan-core builds.
      clan-cache = {
        module = {
          name = "trusted-nix-caches";
          input = "clan-core";
        };
        roles.default.tags = [ "workstation" ];
        # beelink also uses it as a real substituter (see beelink/configuration.nix).
        roles.default.machines.beelink = { };
      };
      # Settings shared by every NetworkManager workstation.
      workstation-common = {
        module = {
          name = "importer";
          input = "clan-core";
        };
        roles.default.tags = [ "workstation" ];
        roles.default.extraModules = [ ./common.nix ];
      };
      # How `clan machines update` / `clan ssh` reach machines over the internet.
      internet = {
        module = {
          name = "internet";
          input = "clan-core";
        };
        roles.default.machines.beelink.settings = {
          host = "192.168.1.150";
          user = "adomas";
        };
      };
    };
    machines = {
      adomo-nixos = {
        imports = [
          ./asus-laptop/configuration.nix
        ];
      };
      adomas-jatuzis-nixos = {
        imports = [
          ./work/configuration.nix
        ];
      };
      adomo-pc-nixos = {
        imports = [
          ./pc/configuration.nix
        ];
      };
      adomo-t14 = {
        imports = [
          ./t14/configuration.nix
        ];
      };
      beelink = {
        imports = [
          ./beelink/configuration.nix
        ];
      };
      # raspberrypi-nixos = nixpkgs.lib.nixosSystem {
      #   inherit specialArgs;
      #   imports = [
      #     ./pi/configuration.nix
      #   ];
      # };

    };
  };
}

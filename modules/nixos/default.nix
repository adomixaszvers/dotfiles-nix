{
  inputs,
  lib,
  self,
  withSystem,
  ...
}:
let
  # Shared modules used by several machines: the machine gets the tag of the same name (see
  # inventory.machines below) and an importer instance adds inputs.self.nixosModules.<tag>.
  # A module used by one or two hosts is imported in the host's configuration.nix instead.
  sharedModuleTags = [
    "avahi"
    "intel-gpu"
    "numtide-cache"
    "xdg-portal"
    "zerotier-hosts"
    "zfs"
  ];
  sharedModuleInstances = lib.genAttrs sharedModuleTags (tag: {
    module = {
      name = "importer";
      input = "clan-core";
    };
    roles.default.tags = [ tag ];
    roles.default.extraModules = [ inputs.self.nixosModules.${tag} ];
  });
in
{
  # Every shared NixOS module lives in this directory as a flake module named after the
  # file: hosts import them as inputs.self.nixosModules.<name> instead of by relative path.
  perSystem =
    { system, ... }:
    {
      nixbotJobs =
        lib.mapAttrs'
          (name: machine: lib.nameValuePair "nixos-${name}" machine.config.system.build.toplevel)
          (
            lib.filterAttrs (
              _: machine: machine.pkgs.stdenv.hostPlatform.system == system
            ) self.nixosConfigurations
          );
    };
  flake.clan = {
    specialArgs = {
      inherit inputs;
      # The flake's pkgs (config.nix), shared by every machine through base.nix instead of each
      # host instantiating nixpkgs again.
      sharedPkgs = withSystem "x86_64-linux" ({ pkgs, ... }: pkgs);
    };
    meta = {
      name = "beastade";
      domain = "beastade.top";
    };
    inventory.machines = {
      adomas-jatuzis-nixos.tags = [
        "workstation"
        "avahi"
        "intel-gpu"
        "numtide-cache"
        "xdg-portal"
        "zerotier-hosts"
      ];
      athena.tags = [
        "workstation"
        "avahi"
        "numtide-cache"
        "xdg-portal"
        "zerotier-hosts"
        "zfs"
      ];
      dionysus.tags = [
        "workstation"
        "numtide-cache"
        "zerotier-hosts"
        "zfs"
      ];
      hermes.tags = [
        "avahi"
        "intel-gpu"
        "numtide-cache"
        "zerotier-hosts"
      ];
      kronos.tags = [
        "workstation"
        "avahi"
        "intel-gpu"
        "xdg-portal"
        "zfs"
      ];
    };
    inventory.instances = sharedModuleInstances // {
      # Private ZeroTier network: hermes is the controller (admits members),
      # the laptops/desktop join as peers. The network id is a public var.
      beastade = {
        module = {
          name = "zerotier";
          input = "clan-core";
        };
        roles.controller.machines.hermes = { };
        roles.peer.machines = {
          adomas-jatuzis-nixos = { };
          athena = { };
          dionysus = { };
        };
      };
      # Let workstations opt into the clan cache for clan-cli / clan-core builds.
      clan-cache = {
        module = {
          name = "trusted-nix-caches";
          input = "clan-core";
        };
        roles.default.tags = [ "workstation" ];
        # hermes also uses it as a real substituter (see machines/hermes/configuration.nix).
        roles.default.machines.hermes = { };
      };
      # Modules every machine uses (workstations and hermes).
      base = {
        module = {
          name = "importer";
          input = "clan-core";
        };
        roles.default.tags = [ "all" ];
        roles.default.extraModules = [ inputs.self.nixosModules.base ];
      };
      # Accounts of the workstations: clan creates the users and their password vars.
      # The password hashes are imported (not generated), see custom.importedVars in workstation.nix.
      user-adomas = {
        module = {
          name = "users";
          input = "clan-core";
        };
        roles.default.tags = [ "workstation" ];
        roles.default.settings.user = "adomas";
      };
      user-root = {
        module = {
          name = "users";
          input = "clan-core";
        };
        roles.default.tags = [ "workstation" ];
        roles.default.settings.user = "root";
      };
      # Settings shared by every NetworkManager workstation: common.nix is a plain
      # NixOS module, workstation.nix adds the clan-specific bits.
      workstation-common = {
        module = {
          name = "importer";
          input = "clan-core";
        };
        roles.default.tags = [ "workstation" ];
        roles.default.extraModules = [
          ../../nixos/common.nix
          inputs.self.nixosModules.workstation
        ];
      };
      # How `clan machines update` / `clan ssh` reach machines: try the LAN first
      # (only reachable at home), then fall back to WireGuard (reachable anywhere).
      # Every internet instance has the same priority, so clan tries the peers in
      # the order of their export key: the instance name decides ("internet" sorts
      # before "wireguard-fallback"; check with `clan network list`).
      internet = {
        module = {
          name = "internet";
          input = "clan-core";
        };
        roles.default.machines = {
          hermes.settings = {
            host = "192.168.1.150";
            user = "root";
          };
          kronos.settings = {
            host = "192.168.1.105";
            user = "root";
          };
          dionysus.settings = {
            host = "192.168.1.108";
            user = "root";
          };
          athena.settings = {
            host = "192.168.1.184";
            user = "root";
          };
        };
      };
      wireguard-fallback = {
        module = {
          name = "internet";
          input = "clan-core";
        };
        roles.default.machines = {
          hermes.settings = {
            host = "10.6.0.1";
            user = "root";
          };
          adomas-jatuzis-nixos.settings = {
            host = "10.6.0.6";
            user = "root";
          };
          kronos.settings = {
            host = "10.6.0.7";
            user = "root";
          };
          dionysus.settings = {
            host = "10.6.0.5";
            user = "root";
          };
          athena.settings = {
            host = "10.6.0.11";
            user = "root";
          };
        };
      };
    };
    # clan picks up machines/<name>/configuration.nix and facter.json itself.
    machines = {
      # raspberrypi-nixos = nixpkgs.lib.nixosSystem {
      #   inherit specialArgs;
      #   imports = [
      #     ./pi/configuration.nix
      #   ];
      # };

    };
  };
}

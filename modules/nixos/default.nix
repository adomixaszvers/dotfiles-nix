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
  # Extra nixosConfigurations names for an existing machine (aliases, not machines):
  # the machines' hostnames, so plain `nh os switch` resolves without -H/--hostname.
  # beelink and adomas-jatuzis-nixos already have hostname == clan name.
  machineAliases = {
    adomo-nixos = "asus";
    adomo-pc-nixos = "pc";
    adomo-t14 = "t14";
  };
in
{
  # Alias outputs so a machine is reachable by its hostname as well as its clan name.
  # nixbotJobs below skips the aliases, so CI still has one job per machine.
  flake.nixosConfigurations = lib.mapAttrs' (
    alias: machine: lib.nameValuePair alias self.nixosConfigurations.${machine}
  ) machineAliases;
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
              name: machine: !(machineAliases ? ${name}) && machine.pkgs.stdenv.hostPlatform.system == system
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
      beelink.tags = [
        "avahi"
        "intel-gpu"
        "zerotier-hosts"
      ];
      adomas-jatuzis-nixos.tags = [
        "workstation"
        "avahi"
        "intel-gpu"
        "xdg-portal"
        "zerotier-hosts"
      ];
      asus.tags = [
        "workstation"
        "avahi"
        "intel-gpu"
        "xdg-portal"
        "zfs"
      ];
      pc.tags = [
        "workstation"
        "zerotier-hosts"
        "zfs"
      ];
      t14.tags = [
        "workstation"
        "avahi"
        "xdg-portal"
        "zerotier-hosts"
        "zfs"
      ];
    };
    inventory.instances = sharedModuleInstances // {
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
          pc = { };
          t14 = { };
        };
      };
      # Let workstations opt into the clan cache for clan-cli / clan-core builds.
      clan-cache = {
        module = {
          name = "trusted-nix-caches";
          input = "clan-core";
        };
        roles.default.tags = [ "workstation" ];
        # beelink also uses it as a real substituter (see machines/beelink/configuration.nix).
        roles.default.machines.beelink = { };
      };
      # Modules every machine uses (workstations and beelink).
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
          asus.settings = {
            host = "192.168.1.105";
            user = "root";
          };
          beelink.settings = {
            host = "192.168.1.150";
            user = "root";
          };
          pc.settings = {
            host = "192.168.1.108";
            user = "root";
          };
          t14.settings = {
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
          beelink.settings = {
            host = "10.6.0.1";
            user = "root";
          };
          adomas-jatuzis-nixos.settings = {
            host = "10.6.0.6";
            user = "root";
          };
          asus.settings = {
            host = "10.6.0.7";
            user = "root";
          };
          pc.settings = {
            host = "10.6.0.5";
            user = "root";
          };
          t14.settings = {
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

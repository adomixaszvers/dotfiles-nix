{ inputs, withSystem, ... }:
{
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
      # Modules every machine uses (workstations and beelink).
      base = {
        module = {
          name = "importer";
          input = "clan-core";
        };
        roles.default.tags = [ "all" ];
        roles.default.extraModules = [ ./base.nix ];
      };
      # Accounts of the workstations: clan creates the users and their password vars.
      # The password hashes are imported (not generated), see custom.importedVars in common.nix.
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
        roles.default.machines = {
          # beelink by name: AdGuard on beelink answers 192.168.1.150 on the LAN and 10.6.0.1
          # over WireGuard (beelink/adguard.nix); the others use their stable WireGuard
          # (10.6.0.0/24) address.
          beelink.settings = {
            host = "bl.beastade.top";
            user = "root";
          };
          adomas-jatuzis-nixos.settings = {
            host = "10.6.0.6";
            user = "root";
          };
          adomo-nixos.settings = {
            host = "10.6.0.7";
            user = "root";
          };
          adomo-pc-nixos.settings = {
            host = "10.6.0.5";
            user = "root";
          };
          adomo-t14.settings = {
            host = "10.6.0.11";
            user = "root";
          };
        };
      };
      # Fallback route to beelink by address over the WireGuard hub, for when the name above
      # does not resolve. clan tries networks of equal priority by their export key, so the
      # instance name has to sort after "internet" (check with `clan network list`).
      wireguard-fallback = {
        module = {
          name = "internet";
          input = "clan-core";
        };
        roles.default.machines.beelink.settings = {
          host = "10.6.0.1";
          user = "root";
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

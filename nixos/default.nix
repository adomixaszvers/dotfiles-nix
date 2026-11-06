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

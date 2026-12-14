{ inputs, pkgs, ... }:
{
  imports = [
    inputs.home-manager.nixosModules.home-manager
  ];
  home-manager = {
    useGlobalPkgs = true;
    useUserPackages = true;
    sharedModules = [ inputs.self.homeModules.sops ];
    extraSpecialArgs = {
      inherit inputs;
      myPkgs = builtins.getAttr pkgs.stdenv.hostPlatform.system inputs.self.packages;
    };
    users.adomas = {
      imports = [ inputs.self.modules.homeManager.beelink ];
      home.stateVersion = "25.05";
    };
  };
}

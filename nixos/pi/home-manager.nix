{ inputs, ... }:
{
  imports = [
    inputs.home-manager.nixosModules.home-manager
  ];
  home-manager = {
    useGlobalPkgs = true;
    useUserPackages = true;
    sharedModules = [ inputs.sops-nix.homeManagerModules.sops ];
    extraSpecialArgs = {
      inherit inputs;
      myPkgs = inputs.self.packages.aarch64-linux;
    };
    users.pi = {
      imports = [ inputs.self.modules.homeManager.pi ];
      home.stateVersion = "25.05";
    };
  };
}

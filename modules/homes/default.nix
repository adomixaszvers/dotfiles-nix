{
  inputs,
  withSystem,
  self,
  ...
}:

let
  inherit (inputs) home-manager;
  buildHomeManager =
    configuration:
    {
      system ? "x86_64-linux",
      username ? "adomas",
      homeDirectory ? "/home/${username}",
    }:
    withSystem system (
      {
        pkgs,
        self',
        ...
      }:
      home-manager.lib.homeManagerConfiguration {
        inherit pkgs;
        modules = [
          self.homeModules.thermal-zone
          self.homeModules.polybar-program
          {
            home = {
              inherit username homeDirectory;
              stateVersion = "25.05";
            };
          }
          inputs.nix-index-database.homeModules.nix-index
          inputs.sops-nix.homeManagerModules.sops
          configuration
        ];
        extraSpecialArgs = {
          inherit inputs system;
          myPkgs = self'.packages;
        };
      }
    );
  work = buildHomeManager self.homeModules.work { };
  asus-laptop = buildHomeManager self.homeModules.asus-laptop { };
  t14 = buildHomeManager self.homeModules.t14 { };
  foreign = buildHomeManager self.homeModules.foreign { };
  pc = buildHomeManager self.homeModules.pc { };
  deck = buildHomeManager self.homeModules.steamdeck { username = "deck"; };
in
{
  flake = {
    # Home-manager modules that NixOS configs (and the work config) import by name.
    modules.homeManager = {
      beelink = self.homeModules.beelink;
      pi = self.homeModules.pi;
      kerberos = ../../machines/adomas-jatuzis-nixos/kerberos/home-manager.nix;
    };
    homeConfigurations = {
      inherit
        work
        asus-laptop
        t14
        foreign
        pc
        deck
        ;
      "adomas@adomo-nixos" = asus-laptop;
      "adomas@adomo-t14" = t14;
      "adomas@arch-vm" = foreign;
      "adomas@adomas-jatuzis-nixos" = work;
      "adomas@adomo-pc-nixos" = pc;
      "deck@steamdeck" = deck;
    };
    nixbotJobs = {
      "x86_64-linux" = {
        home-manager-work = work.activationPackage;
        home-manager-home = asus-laptop.activationPackage;
        home-manager-t14 = t14.activationPackage;
        home-manager-foreign = foreign.activationPackage;
        home-manager-pc = pc.activationPackage;
        home-manager-deck = deck.activationPackage;
      };
    };
  };
}

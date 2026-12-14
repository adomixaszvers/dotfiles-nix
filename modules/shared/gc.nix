let
  settings = {
    automatic = true;
    dates = "weekly";
    options = "-d --delete-older-than 14d";
  };
in
{
  flake.homeModules.gc = {
    nix.gc = settings;
  };
  flake.nixosModules.gc = {
    nix.gc = settings;
  };
}

{ self, ... }:
{
  flake.homeModules.foreign =
    { pkgs, ... }:
    {
      imports = [ self.homeModules.cli ];
      home.packages = [
        # keep-sorted start
        pkgs.hostname
        pkgs.nix
        # keep-sorted end
      ];
      services.gpg-agent.enable = false;
      targets.genericLinux.enable = true;
    };
}

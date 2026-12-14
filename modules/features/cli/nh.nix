{
  flake.homeModules.nh =
    { config, ... }:
    {
      programs.nh = {
        enable = true;
        flake = "git+file://${config.xdg.configHome}/nixpkgs";
      };
    };
}

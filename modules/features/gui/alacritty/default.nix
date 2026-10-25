{
  flake.homeModules.alacritty = {
    programs.alacritty = {
      enable = true;
      settings = {
        window.opacity = 1.0;
      };
    };
    stylix.targets.alacritty.enable = true;
  };
}

{
  flake.homeModules.cli-env = {
    home = {
      sessionVariables = {
        EDITOR = "nvim";
        MANPAGER = "sh -c 'col -bx | bat -l man -p'";
        MANROFFOPT = "-c";
      };
      shellAliases.hcd = "cd ~/.config/nixpkgs";
    };
    xdg.enable = true;
  };
}

{
  flake.homeModules.z-lua = {
    programs.z-lua = {
      enable = true;
      options = [ "once" ];
    };
  };
}

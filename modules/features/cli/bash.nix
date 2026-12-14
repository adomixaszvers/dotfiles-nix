{
  flake.homeModules.bash = {
    programs.bash = {
      enable = true;
      historyControl = [
        "erasedups"
        "ignoredups"
        "ignorespace"
      ];
    };
  };
}

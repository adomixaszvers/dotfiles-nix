{
  flake.homeModules.fzf = {
    programs.fzf = {
      changeDirWidget.command = "bfs -type d";
      defaultCommand = "fd --type f";
      enable = true;
      enableBashIntegration = true;
      enableZshIntegration = true;
      fileWidget.command = "fd --type f";
      historyWidget.command = ""; # should be handled by atuin
    };
  };
}

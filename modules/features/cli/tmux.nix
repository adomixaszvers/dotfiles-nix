{
  flake.homeModules.tmux =
    { pkgs, ... }:
    {
      programs.tmux = {
        enable = true;
        keyMode = "vi";
        mouse = true;
        terminal = "screen-256color";
        plugins = [
          {
            plugin = pkgs.tmuxPlugins.mode-indicator;
            extraConfig = ''
              set -g status-right '%Y-%m-%d %H:%M #{tmux_mode_indicator}'
            '';
          }
        ];
      };
    };
}

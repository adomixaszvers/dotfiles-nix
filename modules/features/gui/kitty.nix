{
  flake.homeModules.kitty = {
    programs.kitty = {
      enable = true;
      settings = {
        # workaround for https://github.com/kovidgoyal/kitty/issues/10066
        auto_reload_config = -1;
        bold_font = "auto";
        italic_font = "auto";
        bold_italic_font = "auto";
        enable_audio_bell = false;
        envinclude = "KITTY_CONF_*";
        cursor_trail = 10;
        cursor_trail_start_threshold = 0;
        cursor_trail_decay = "0.01 0.05";
        remember_window_size = false;
        scrollback_pager = " nvim --cmd 'set eventignore=FileType' +'nnoremap q ZQ' +'call nvim_open_term(0, {})' +'set nomodified nolist' +'$' -";
        # custom_shaders = "cursor-trail-lightning";
      };
    };
    programs.zsh.initContent = # bash
      ''
        if [ "$TERM" = 'xterm-kitty' ] && [ -x "$(command -v kitty)" ] && [ -n "$DISPLAY" ]; then
          alias ssh='kitty +kitten ssh'
        fi
      '';
    stylix.targets.kitty = {
      enable = true;
      # workaround for bright green looking like black color
      variant256Colors = true;
    };
  };
}

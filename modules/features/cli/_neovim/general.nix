{ pkgs, ... }:
{
  specs = {
    general = {
      data = builtins.attrValues {
        inherit (pkgs.vimPlugins)
          # keep-sorted start
          conform-nvim
          fzf-lua
          gitsigns-nvim
          lazydev-nvim
          nvim-sops
          vim-commentary
          vim-fugitive
          # rainbow-delimiters-nvim
          vim-repeat
          vim-sneak
          vim-suda
          vim-surround
          vim-unimpaired
          vim-vinegar
          which-key-nvim
          yuck-vim
          # keep-sorted end
          ;
      };
      runtimePkgs = builtins.attrValues {
        inherit (pkgs)
          # keep-sorted start
          deadnix
          nixfmt
          ripgrep
          statix
          stylua
          # keep-sorted end
          ;
      };
    };
    lazy = {
      lazy = true;
      data = builtins.attrValues {
        inherit (pkgs.vimPlugins)
          # keep-sorted start
          fidget-nvim
          lualine-nvim
          nvim-web-devicons
          # keep-sorted end
          ;
      };
    };
    themer = {
      data = builtins.attrValues {
        inherit (pkgs.vimPlugins)
          # keep-sorted start
          catppuccin-nvim
          vim-colors-solarized
          # keep-sorted end
          ;
      };
    };
    blink-cmp = {
      data = [
        pkgs.vimPlugins.blink-cmp
      ];
    };
  };
}

{ self, ... }:
{
  flake.homeModules.cli = {
    imports = builtins.attrValues {
      inherit (self.homeModules)
        bash
        broot
        cli-env
        cli-packages
        direnv
        eza
        fzf
        gc
        git
        gnupg
        jujutsu
        lazygit
        less
        neovim
        nh
        nix-registry
        repack-nix-tarball-cache
        ssh-agent
        tmux
        z-lua
        zsh
        ;
    };
  };
}

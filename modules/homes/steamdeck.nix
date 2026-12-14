{ self, ... }:
{
  flake.homeModules.steamdeck =
    {
      config,
      pkgs,
      inputs,
      lib,
      ...
    }:
    {
      imports = builtins.attrValues {
        inherit (self.homeModules)
          # keep-sorted start
          cli
          firefox
          fonts
          kitty
          stylix
          # keep-sorted end
          ;
      };
      fonts.fontconfig.enable = true;
      home.packages = [
        # keep-sorted start
        # glibc_multi
        pkgs.xsel
        # keep-sorted end
      ];
      home.sessionVariables = {
        SSH_AUTH_SOCK = "\${XDG_RUNTIME_DIR}/ssh-agent";
      };
      manual.html.enable = true;
      programs = {
        keepassxc.enable = true;
        gpg.enable = lib.mkForce false;
        bash.profileExtra = ''
          NIX_PATHS=""
          NON_NIX_PATHS=""
          for p in $(echo $PATH| tr ':' ' '); do
            case $p in
              *nix*) NIX_PATHS="$NIX_PATHS''${NIX_PATHS:+:}$p"
              ;;
              *) NON_NIX_PATHS="$NON_NIX_PATHS''${NON_NIX_PATHS:+:}$p"
              ;;
            esac
          done;
          export PATH="$NON_NIX_PATHS:$NIX_PATHS"
        '';
        firefox = {
          # firefox # does not detect amd gpu
          package = config.lib.nixGL.wrap pkgs.firefox;
        };
        kitty.package = config.lib.nixGL.wrap pkgs.kitty;
        ssh = {
          enable = true;
          enableDefaultConfig = false;
          settings."*".PKCS11Provider = "${pkgs.yubico-piv-tool}/lib/libykcs11.so";
        };
      };
      services = {
        syncthing = {
          enable = true;
          # tray.enable = true;
        };
      };
      targets.genericLinux = {
        enable = true;
        nixGL = {
          defaultWrapper = "mesa";
          installScripts = [ "mesa" ];
          inherit (inputs.nixGL) packages;
        };
      };
      wrappers = {
        neovim.enable = false;
        neovim-nix.enable = true;
      };
    };
}

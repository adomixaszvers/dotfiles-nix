{ self, ... }:
{
  perSystem = { pkgs, ... }: {
    devShells.awesomewm = pkgs.mkShellNoCC {
      name = "awesomewm-shell";
      packages = [
        # keep-sorted start
        pkgs.luaPackages.luacheck
        pkgs.stylua
        # keep-sorted end
      ];
    };
  };
  flake.homeModules.awesomewm =
    { pkgs, ... }:
    {
      imports = [ self.homeModules.picom ];
      services.pasystray.enable = true;
      xsession.windowManager.awesome = {
        enable = true;
      };
      xdg.configFile =
        let
          copycats = pkgs.fetchFromGitHub {
            owner = "lcpz";
            repo = "awesome-copycats";
            rev = "affb71fa9ea69460208590f90383b3b0e8bab9f0";
            hash = "sha256-IzjP2leNTI0RRwkdS+V1RgSWjaVTQ9WCcOXT3S4k0pg=";
          };
        in
        {
          "awesome/lain" = {
            source = "${copycats}/lain";
          };
          "awesome/freedesktop" = {
            source = "${copycats}/freedesktop";
          };
          "awesome/themes" = {
            source = "${copycats}/themes";
          };
          "awesome/rc.lua" = {
            source = ./rc.lua;
            onChange = "pidof .awesome-wrapped 1>/dev/null && awesome-client 'awesome.restart()' || true ";
          };
          "awesome/scratch.lua".source = pkgs.fetchurl {
            url = "https://raw.githubusercontent.com/notnew/awesome-scratch/master/scratch.lua";
            sha256 = "0jskdpfkk4n23skgsa144pnljrgv5rb0gd5jmqlgpzg8729717sd";
          };
          "awesome/sharedtags" = {
            source = pkgs.fetchFromGitHub {
              # branch = "v4.0";
              owner = "Drauthius";
              repo = "awesome-sharedtags";
              rev = "346ec10905a38c7a68504ccc3322fb98f95d70fc";
              hash = "sha256-Aqf44l3efSbABobWXdC3w34lhHMMzbBFZyfw0Ix/7mw=";
            };
          };
        };
    };
}

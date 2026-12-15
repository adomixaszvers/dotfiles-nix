{
  flake.homeModules.keepassxc-polkit = {
    services.polkit-gnome.enable = true;
  };
  flake.nixosModules.keepassxc-polkit =
    # KeePassXC's Quick Unlock needs its polkit action installed system-wide; the
    # policy-only package keeps the app itself (and Qt) out of the system closure.
    { pkgs, ... }:
    {
      environment.systemPackages = [
        (pkgs.runCommandLocal "keepassxc-polkit-policy" { } ''
          install -Dm644 \
            ${pkgs.keepassxc}/share/polkit-1/actions/org.keepassxc.KeePassXC.policy \
            $out/share/polkit-1/actions/org.keepassxc.KeePassXC.policy
        '')
      ];
    };
}

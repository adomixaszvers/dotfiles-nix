{
  config,
  lib,
  pkgs,
  ...
}:
{
  networking.firewall.interfaces = {
    wg0.allowedTCPPorts = [ config.services.xrdp.port ];
    "zt*".allowedTCPPorts = [ config.services.xrdp.port ];
  };
  services.xrdp = {
    enable = true;
    extraConfDirCommands =
      let
        cfg = config.services.xrdp;
        # xorgxrdp recreates the keyboard about 2 s after a client connects, which resets the layout
        # to the one from xrdp_keyboard.ini and turns Num Lock off, so apply ours later
        applyKeyboard = pkgs.writeShellScript "xrdp-apply-keyboard" ''
          exec >> "''${XDG_RUNTIME_DIR:-/tmp}/xrdp-keyboard.log" 2>&1
          echo "$1 DISPLAY=$DISPLAY $(date)"
          sleep 5
          ${pkgs.setxkbmap}/bin/setxkbmap lt,us -option grp:caps_toggle -model pc104
          echo "setxkbmap rc=$? $(date)"
          ${pkgs.numlockx}/bin/numlockx on
          echo "numlockx rc=$? $(date)"
        '';
      in
      # bash
      ''
        cp ${builtins.path { path = "${./km-00010427.ini}"; }} $out/km-00010427.ini
        cp ${builtins.path { path = "${./xrdp_keyboard.ini}"; }} $out/xrdp_keyboard.ini

        cat > $out/startwm.sh <<EOF
        #!/bin/sh
        . /etc/profile
        ${lib.optionalString cfg.audio.enable "${cfg.audio.package}/libexec/pulseaudio-xrdp-module/pulseaudio_xrdp_init"}
        ${applyKeyboard} login &
        if [ -f ~/startwm.sh ] && [ -x ~/startwm.sh ]; then
          ~/startwm.sh
        else
          ${cfg.defaultWindowManager}
        fi
        EOF
        chmod +x $out/startwm.sh

        # sesman runs this as the session user on every reconnect (startwm.sh does not)
        cat > $out/reconnectwm.sh <<EOF
        #!/bin/sh
        ${applyKeyboard} reconnect &
        EOF
        chmod +x $out/reconnectwm.sh
      '';
  };
  security.pam.services.xrdp-sesman = {
    enableGnomeKeyring = true;
    fprintAuth = false;
  };
}

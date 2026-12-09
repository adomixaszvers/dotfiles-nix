{
  config,
  lib,
  pkgs,
  ...
}:
{
  networking.firewall.interfaces = {
    wg0.allowedTCPPorts = [ config.services.xrdp.port ];
    ztzlgoe57z.allowedTCPPorts = [ config.services.xrdp.port ];
  };
  services.xrdp = {
    enable = true;
    extraConfDirCommands =
      let
        cfg = config.services.xrdp;
      in
      # bash
      ''
        cp ${builtins.path { path = "${./km-00010427.ini}"; }} $out/km-00010427.ini
        cp ${builtins.path { path = "${./xrdp_keyboard.ini}"; }} $out/xrdp_keyboard.ini

        cat > $out/startwm.sh <<EOF
        #!/bin/sh
        . /etc/profile
        ${lib.optionalString cfg.audio.enable "${cfg.audio.package}/libexec/pulseaudio-xrdp-module/pulseaudio_xrdp_init"}
        if [ -f ~/startwm.sh ] && [ -x ~/startwm.sh ]; then
          ~/startwm.sh
        else
          ${cfg.defaultWindowManager}
        fi
        EOF
        chmod +x $out/startwm.sh

        # sesman runs this as the session user on every reconnect (startwm.sh does not)
        # xorgxrdp reloads the client's layout (-> us) a few seconds after (re)connect, so apply ours later
        cat > $out/reconnectwm.sh <<EOF
        #!/bin/sh
        (
          echo "\$(date) reconnect DISPLAY=\$DISPLAY XAUTHORITY=\$XAUTHORITY"
          sleep 5
          ${pkgs.setxkbmap}/bin/setxkbmap lt,us -option grp:caps_toggle -model pc104
          ${pkgs.numlockx}/bin/numlockx on
          echo "\$(date) applied rc=\$?"
        ) >> "\''${XDG_RUNTIME_DIR:-/tmp}/xrdp-reconnect.log" 2>&1 &
        EOF
        chmod +x $out/reconnectwm.sh
      '';
  };
  security.pam.services.xrdp-sesman = {
    enableGnomeKeyring = true;
    fprintAuth = false;
  };
}

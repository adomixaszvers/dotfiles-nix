{
  flake.homeModules.gnupg =
    {
      lib,
      pkgs,
      config,
      ...
    }:
    let
      provider = "${config.home.profileDirectory}/lib/libykcs11.so";
    in
    {
      home.packages = [
        # Temporarily give scdaemon exclusive card access so it caches the PIN
        # across a batch of operations that would otherwise prompt repeatedly.
        (pkgs.writeShellApplication {
          name = "gpg-exclusive";
          runtimeInputs = with pkgs; [
            coreutils
            gnugrep
            gnupg
            openssh
            procps
            systemd
          ];
          text = ''
            conf="$HOME/.gnupg/scdaemon.conf"
            provider="${provider}"

            backup=""
            backup_kind=""

            restore() {
              if [ -n "$backup" ]; then
                rm -f "$conf"
                if [ "$backup_kind" = symlink ]; then
                  ln -s "$backup" "$conf"
                else
                  cp -p "$backup" "$conf"
                  rm -f "$backup"
                fi
              fi
              gpgconf --kill scdaemon >/dev/null 2>&1 || true
            }
            trap restore EXIT

            if [ ! -e "$conf" ]; then
              echo "gpg-exclusive: $conf not found" >&2
              exit 1
            fi
            if [ ! -e "$provider" ]; then
              echo "gpg-exclusive: $provider not found (is the SSH agent module enabled?)" >&2
              exit 1
            fi

            unloaded=0
            agent_pid=$(systemctl --user show ssh-agent.service --property=MainPID --value 2>/dev/null || true)
            if [ -n "$agent_pid" ] && [ "$agent_pid" != 0 ] &&
              pgrep -P "$agent_pid" -f ssh-pkcs11-helper >/dev/null; then
              if ssh-add -e "$provider" >/dev/null 2>&1; then
                unloaded=1
              fi
            fi

            if [ -L "$conf" ]; then
              backup_kind="symlink"
              backup=$(readlink -f "$conf")
            else
              backup_kind="file"
              backup=$(mktemp)
              cp -p "$conf" "$backup"
            fi

            echo "gpg-exclusive: exclusive card access until this command exits" >&2
            gpgconf --kill scdaemon >/dev/null 2>&1 || true
            exclusive=$(mktemp)
            grep -v '^[[:space:]]*pcsc-shared[[:space:]]*$' "$conf" >"$exclusive" || true
            rm -f "$conf"
            cp "$exclusive" "$conf"
            rm -f "$exclusive"
            chmod 600 "$conf"

            if [ "$#" -eq 0 ]; then
              "''${SHELL:-$BASH}"
            else
              "$@"
            fi

            if [ "$unloaded" = 1 ]; then
              echo "gpg-exclusive: run sshyk to reload the PIV key into ssh-agent" >&2
            fi
          '';
        })
      ];
      home.file.".gnupg/gnupg-pkcs11-scd.conf".text = ''
        provider-ykcs11-library "${pkgs.yubico-piv-tool}/lib/libykcs11.so"
      '';
      programs.gpg = {
        enable = true;
        settings.keyserver = "keyserver.ubuntu.com";
        scdaemonSettings = {
          reader-port = "Yubico Yubi";
          disable-ccid = true;
          pcsc-shared = true;
        };
      };
      services.gpg-agent = {
        enable = lib.mkDefault true;
        pinentry.package = pkgs.pinentry-qt;
        enableSshSupport = false; # cannot add yubikey piv
        enableExtraSocket = true;
      };
    };
}

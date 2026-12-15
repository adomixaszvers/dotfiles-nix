{
  flake.homeModules.ssh-agent =
    { pkgs, config, ... }:
    {
      home.packages = [
        pkgs.yubico-piv-tool
        (pkgs.writers.writeDashBin "sshyk" ''
          provider=${config.home.profileDirectory}/lib/libykcs11.so
          agent_pid=$(systemctl --user show ssh-agent.service --property=MainPID --value 2>/dev/null || true)

          # Removing a provider while ssh-pkcs11-helper is gone crashes ssh-agent,
          # so only drop it when the helper is alive. A second add would be fatal.
          if [ -n "$agent_pid" ] && [ "$agent_pid" != 0 ] \
            && pgrep -P "$agent_pid" -f ssh-pkcs11-helper >/dev/null; then
            ssh-add -e "$provider" >/dev/null 2>&1 || true
          fi

          if ! ssh-add -s "$provider"; then
            # Stale provider or no running agent: a fresh agent is the only recovery.
            systemctl --user restart ssh-agent.service
            sleep 1
            ssh-add -s "$provider"
          fi
        '')
      ];
      services.ssh-agent = {
        enable = true;
        pkcs11Whitelist = [ "/nix/store/*" ];
      };
      # A restart would drop the Yubikey identity added with ssh-add -s.
      systemd.user.services.ssh-agent.Unit.X-SwitchMethod = "keep-old";
    };
}

{
  perSystem = { pkgs, ... }: {
    # Manual helper: expose the OpenCode background service on the WireGuard address.
    # `opencode` itself is taken from PATH (the home-manager wrapped one).
    packages.opencode-wg = pkgs.writeShellApplication {
      name = "opencode-wg";
      runtimeInputs = with pkgs; [
        coreutils
        gawk
        iproute2
        jq
      ];
      text = builtins.readFile ./opencode-wg.sh;
    };
  };
}

{
  flake.nixosModules.nftables =
    { pkgs, ... }:
    {
      networking.nftables.enable = true;
      # The nf_tables build of iptables: the command exists for habit, but its rules
      # are translated to (and listed from) nftables.
      environment.systemPackages = [ pkgs.iptables ];
    };
}

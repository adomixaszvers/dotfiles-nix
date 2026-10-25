{
  flake.nixosModules.ld-link =
    { pkgs, ... }:
    {
      systemd.tmpfiles.rules = [
        "L+ /lib64/ld-linux-x86-64.so.2 - - - - ${pkgs.glibc}/lib64/ld-linux-x86-64.so.2"
      ];
    };
}

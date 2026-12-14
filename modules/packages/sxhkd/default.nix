{
  perSystem =
    { pkgs, ... }:
    {
      packages.sxhkd = pkgs.sxhkd.overrideAttrs (old: {
        patches = (old.patches or [ ]) ++ [ ./sxhkd.patch ];
      });
    };
}

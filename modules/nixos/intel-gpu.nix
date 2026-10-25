{
  flake.nixosModules.intel-gpu =
    # Intel integrated graphics: video acceleration (VA-API, oneVPL) and OpenCL, and the i915
    # driver in the initrd. This is what nixos-hardware's common-gpu-intel set; facter detects the
    # GPU but does not install userspace drivers.
    { pkgs, ... }:
    {
      boot.initrd.kernelModules = [ "i915" ];
      hardware.graphics = {
        extraPackages = [
          pkgs.intel-vaapi-driver
          pkgs.intel-media-driver
          pkgs.intel-compute-runtime
          pkgs.vpl-gpu-rt
        ];
        extraPackages32 = [
          pkgs.driversi686Linux.intel-vaapi-driver
          pkgs.driversi686Linux.intel-media-driver
        ];
      };
    };
}

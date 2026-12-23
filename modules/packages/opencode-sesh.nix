{
  perSystem = { pkgs, self', ... }: {
    # The terminal picker only; the package's bin/ also holds the panel's internal helper scripts.
    packages.sesh = pkgs.linkFarm "sesh" [
      {
        name = "bin/sesh";
        path = "${self'.packages.opencode-sesh}/bin/sesh";
      }
    ];
    packages.opencode-sesh = pkgs.callPackage (
      {
        lib,
        stdenvNoCC,
        fetchurl,
      }:
      let
        npmPackage =
          {
            name,
            version,
            hash,
          }:
          fetchurl {
            url = "https://registry.npmjs.org/${name}/-/${name}-${version}.tgz";
            inherit hash;
          };
        # node_modules of the prebuilt TUI panel (from its package.json).
        nodeModules = {
          ansi-regex = npmPackage {
            name = "ansi-regex";
            version = "6.6.0";
            hash = "sha256-37OG/QIWH5YzaL6Q6cZhYnemZELOGG3YuVN5mpHTDDs=";
          };
          get-east-asian-width = npmPackage {
            name = "get-east-asian-width";
            version = "1.7.0";
            hash = "sha256-Nxx7CUcx7FhIAlpxOesF+swjzxi9Vu2PdVNk5LkOvTU=";
          };
          string-width = npmPackage {
            name = "string-width";
            version = "9.0.0";
            hash = "sha256-aBJOGhMe4K/5Ndho2vRFgYl9VJpeyhjzFg7JVwZVA18=";
          };
          strip-ansi = npmPackage {
            name = "strip-ansi";
            version = "7.2.0";
            hash = "sha256-L6Ad6GpQIu8ydzq7xOhKU6HF0x9aXL8D7SV18QQIVD8=";
          };
        };
      in
      stdenvNoCC.mkDerivation (finalAttrs: {
        pname = "opencode-sesh";
        version = "2.10.0";

        src = npmPackage {
          name = "opencode-sesh";
          inherit (finalAttrs) version;
          hash = "sha256-Fo+oTYFU8t7vF6PvIlpX4FiJtgI6W+PYi4/8dogJQgw=";
        };
        sourceRoot = "package";

        # Upstream labels the (macOS) Option key; on Linux the same bindings are Alt.
        postPatch = ''
          substituteInPlace dist/tui.js \
            --replace-fail 'option+' 'alt+' \
            --replace-fail 'Option-' 'Alt-'
        '';

        dontBuild = true;

        installPhase = ''
          runHook preInstall
          mkdir -p $out
          cp -r . $out
          mkdir -p $out/node_modules
          ${lib.concatStrings (
            lib.mapAttrsToList (name: tarball: ''
              mkdir -p $out/node_modules/${name}
              tar xzf ${tarball} -C $out/node_modules/${name} --strip-components=1
            '') nodeModules
          )}
          runHook postInstall
        '';

        meta = {
          description = "Session browser, picker and sidebar for the OpenCode TUI";
          homepage = "https://github.com/ozandogrultan/opencode-sesh";
          license = lib.licenses.mit;
        };
      })
    ) { };
  };
}

{
  perSystem = { pkgs, ... }: {
    packages.hunspell-lt = pkgs.callPackage (
      {
        stdenv,
        fetchFromGitHub,
        python3,
      }:
      let
        dictFileName = "lt_LT";
        readmeFile = "README";
      in
      stdenv.mkDerivation rec {
        pname = "hunspell-dict-lt";
        version = "unstable-2026-12-20";
        src = fetchFromGitHub {
          owner = "ispell-lt";
          repo = "ispell-lt";
          rev = "972d0319c6fe1c96b924323b861471dfbf211b24";
          hash = "sha256-vZSGqBg6LBhTdyswwcZXwLRd+MyKUhH4QdHsbp5Czoo=";
        };
        buildInputs = [ python3 ];
        patchPhase = ''
          patchShebangs tools
        '';
        installPhase = ''
          # hunspell dicts
          install -dm755 "$out/share/hunspell"
          install -m644 build/myspell/${dictFileName}.dic "$out/share/hunspell/"
          install -m644 build/myspell/${dictFileName}.aff "$out/share/hunspell/"
          # myspell dicts symlinks
          install -dm755 "$out/share/myspell/dicts"
          ln -sv "$out/share/hunspell/${dictFileName}.dic" "$out/share/myspell/dicts/"
          ln -sv "$out/share/hunspell/${dictFileName}.aff" "$out/share/myspell/dicts/"
          # docs
          install -dm755 "$out/share/doc"
          install -m644 ${readmeFile} $out/share/doc/${pname}.txt
          runHook postInstall
        '';
      }
    ) { };
  };
}

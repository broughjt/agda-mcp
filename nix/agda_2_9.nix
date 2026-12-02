# Overlay that replaces Agda 2.8 with Agda 2.9. Because `agdaPackages` follows
# `haskellPackages.Agda`, Agda libraries will be rebuilt too, which is what we
# want because the interface file format changes between versions.
agda: _: prev: {
  haskellPackages = prev.haskellPackages.override {
    overrides = self: _: {
      Agda = prev.lib.pipe (self.callCabal2nix "Agda" agda { }) (
        with prev.haskell.lib.compose;
        [
          (enableCabalFlag "optimise-heavily")
          (enableCabalFlag "debug")
          (overrideCabal (drv: {
            mainProgram = "agda";
            postInstall = drv.postInstall or "" + ''
              agdaExe=''${bin:-$out}/bin/agda
              (cd "$("$agdaExe" --print-agda-data-dir)/lib/prim" && "$agdaExe" --build-library)
            '';
          }))
          enableSeparateBinOutput
          disableLibraryProfiling
          dontHaddock
          dontCheck
        ]
      );
    };
  };
}

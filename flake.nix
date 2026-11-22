{
  description = "Agda MCP";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    agda = {
      url = "github:agda/agda/v2.9.0";
      flake = false;
    };
    agda-stdlib = {
      url = "github:agda/agda-stdlib";
      flake = false;
    };
  };

  outputs =
    { nixpkgs, flake-utils, agda, agda-stdlib, ... }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        hackage =
          self: pkg: ver: sha256:
          self.callHackageDirect { inherit pkg ver sha256; };
        haskellPackages = pkgs.haskellPackages.override {
          overrides = self: super: {
            # Replacing Agda drops what nixpkgs' configuration-nix.nix does to
            # its own, so the first four steps repeat it.
            Agda = pkgs.lib.pipe (self.callCabal2nix "Agda" agda { }) (
              with pkgs.haskell.lib.compose;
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
                # Nothing here uses the profiling libraries, the documentation or
                # the test suite, and building them would more than double the
                # build time.
                disableLibraryProfiling
                dontHaddock
                dontCheck
              ]
            );
            # nixpkgs ships jsonrpc 0.2.0.0.
            jsonrpc = hackage self "jsonrpc" "0.2.1.0" "sha256-Yq7+ZGyazdN+KfJQIE8F4CZRQ87+f2iOJg2ma1+ZefE=" { };
            # nixpkgs ships mcp-server 0.1, but we need the 0.3 API.
            mcp-server = hackage self "mcp-server" "0.3.0.1" "sha256-SFPX03m6UhuyQfnoxiiRSegZp7tkhZ0zeS/GGJtC1U4=" {
              # mcp-server needs crypton >= 1.1.4; nixpkgs ships 1.0.6.
              crypton = hackage self "crypton" "2.2.6" "sha256-Ll/UXRpvON64iincSgzFkcIA9CK9EeAygcjveYTlVoU=" { };
            };
            # warp's `x509` flag pulls in crypton-x509, which needs crypton < 1.1
            # and so would put a second crypton beside mcp-server's. We do not
            # serve HTTPS.
            warp = pkgs.haskell.lib.disableCabalFlag super.warp "x509";
            # mcp-server's HTTP transport uses `hOrigin`, which nixpkgs'
            # http-types 0.12.4 predates. We do not serve HTTP, but the module
            # is still part of the library and has to compile.
            http-types = pkgs.haskell.lib.dontCheck (
              hackage self "http-types" "0.12.6" "sha256-bGrVUTZnP1NFVwR0apgNLolKPW3cJdVW4jSBSlV7srg=" { }
            );
          };
        };
        # Agda libraries carry interface files built by the Agda that built
        # them, so they have to come from the same Agda as ours.
        agdaPackages = pkgs.agdaPackages.override { inherit (haskellPackages) Agda; };
        standardLibrary = agdaPackages.standard-library.overrideAttrs {
          version = "3.0-unstable";
          src = agda-stdlib;
        };
        packageName = "agda-mcp";
        # The test suite resolves the pinned standard library through
        # AGDA_MCP_STDLIB, so the check phase needs it exactly as the dev shell
        # does. Without it every case fails on a missing library. It also starts
        # the daemon from PATH, where `cabal test` puts it and Setup does not.
        unwrapped = pkgs.haskell.lib.overrideCabal (haskellPackages.callCabal2nix packageName ./. { }) (
          drv: {
            preCheck = (drv.preCheck or "") + ''
              export AGDA_MCP_STDLIB=${standardLibrary}
              export PATH=$PWD/dist/build/agdai-daemon:$PATH
            '';
            # Agda is built without profiling libraries, so ours cannot have them.
            enableLibraryProfiling = false;
          }
        );
        # `agdai` finds the daemon on PATH, so it is wrapped to put this
        # package's daemon first there. The daemon and `agda-mcp` are wrapped to
        # start every session from the given Agda arguments.
        wrapped =
          agdaArguments:
          pkgs.runCommand packageName
            {
              nativeBuildInputs = [ pkgs.makeWrapper ];
              meta.mainProgram = packageName;
            }
            ''
              mkdir -p $out/bin
              for server in agdai-daemon agda-mcp; do
                makeWrapper ${unwrapped}/bin/$server $out/bin/$server \
                  --add-flags ${pkgs.lib.escapeShellArg (pkgs.lib.escapeShellArgs agdaArguments)}
              done
              makeWrapper ${unwrapped}/bin/agdai $out/bin/agdai \
                --prefix PATH : $out/bin
            '';
        # Mirrors `agda.withPackages` by cooking up a libraries file listing the
        # selected libraries and starting the daemon and `agda-mcp` with
        # `--library-file`.
        withPackages =
          selection:
          let
            selected = if builtins.isList selection then selection else selection agdaPackages;
            libraries = pkgs.writeText "libraries" (
              pkgs.lib.concatMapStringsSep "\n" (library: "${library}/${library.libraryFile}") selected
            );
          in
          wrapped [ "--library-file=${libraries}" ];
        package = wrapped [ ] // { inherit unwrapped withPackages; };
      in
      {
        packages = {
          default = package;
          ${packageName} = package;
        };

        checks.${packageName} = unwrapped;

        apps.default = {
          type = "app";
          program = "${package}/bin/${packageName}";
          meta.description = "Run ${packageName}";
        };

        devShells.default = haskellPackages.shellFor {
          packages = _: [ unwrapped ];

          AGDA_MCP_STDLIB = standardLibrary;

          buildInputs = [
            pkgs.cabal-install
            pkgs.haskell-language-server
            pkgs.fourmolu
            pkgs.hlint
            pkgs.ghcid
            pkgs.zlib
            haskellPackages.tasty
            haskellPackages.tasty-hunit
            haskellPackages.temporary
          ];
        };
      }
    );
}

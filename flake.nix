{
  description = "Agda MCP";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    agda = {
      url = "github:agda/agda/v2.9.0";
      flake = false;
    };
  };

  outputs =
    { nixpkgs, flake-utils, agda, ... }:
    let
      packageName = "agda-mcp";

      # The packages nixpkgs lacks or ships too old, added to a Haskell package
      # set without changing the Agda in it.
      withDependencies =
        haskellPackages:
        haskellPackages.extend (
          self: _:
          let
            hackage =
              pkg: ver: sha256:
              self.callHackageDirect { inherit pkg ver sha256; };
          in
          {
            # nixpkgs ships jsonrpc 0.2.0.0.
            jsonrpc = hackage "jsonrpc" "0.2.1.0" "sha256-Yq7+ZGyazdN+KfJQIE8F4CZRQ87+f2iOJg2ma1+ZefE=" { };
            # nixpkgs ships mcp-server 0.2.0.2, but we need the 0.3 API.
            mcp-server = hackage "mcp-server" "0.3.0.2" "sha256-cSMLff+KPdMXHBSx/Mq8jQDidJJ2jkrulQIMa2ZhGYI=" { };
          }
        );

      # The front ends built against the Agda of `haskellPackages`, whose
      # libraries `agdaPackages` must have been built with.
      frontEndsWith =
        pkgs: haskellPackages: agdaPackages:
        let
          unwrapped = pkgs.lib.pipe ((withDependencies haskellPackages).callCabal2nix packageName ./. { }) (
            with pkgs.haskell.lib.compose;
            [
              # The test suite resolves the pinned standard library through
              # AGDA_MCP_STDLIB, so the check phase needs it exactly as the dev
              # shell does. Without it every case fails on a missing library. It
              # also starts the daemon from PATH, where `cabal test` puts it and
              # Setup does not.
              (overrideCabal (drv: {
                preCheck = (drv.preCheck or "") + ''
                  export AGDA_MCP_STDLIB=${agdaPackages.standard-library}
                  export PATH=$PWD/dist/build/agdai-daemon:$PATH
                '';
              }))
              # Keeps GHC and the Haskell libraries out of the front ends'
              # closures. It also turns off library profiling, which our Agda
              # 2.9.0 is built without.
              justStaticExecutables
            ]
          );
          # Each front end is a package of wrappers around the one cabal build.
          # The servers, `agdai-daemon` and `agda-mcp`, are wrapped to start
          # every session from the given Agda arguments; `agdai` finds the
          # daemon on PATH, so it is wrapped to put its own package's daemon
          # first there.
          frontEnds = {
            agdai = agdaArguments: ''
              makeWrapper ${unwrapped}/bin/agdai-daemon $out/bin/agdai-daemon \
                --add-flags ${pkgs.lib.escapeShellArg (pkgs.lib.escapeShellArgs agdaArguments)}
              makeWrapper ${unwrapped}/bin/agdai $out/bin/agdai \
                --prefix PATH : $out/bin
            '';
            agda-mcp = agdaArguments: ''
              makeWrapper ${unwrapped}/bin/agda-mcp $out/bin/agda-mcp \
                --add-flags ${pkgs.lib.escapeShellArg (pkgs.lib.escapeShellArgs agdaArguments)}
            '';
          };
          frontEnd =
            name:
            let
              wrapped =
                agdaArguments:
                pkgs.runCommand name
                  {
                    nativeBuildInputs = [ pkgs.makeWrapper ];
                    meta.mainProgram = name;
                  }
                  ''
                    mkdir -p $out/bin
                    ${frontEnds.${name} agdaArguments}
                  '';
              # Starts the server with `--library-file` specifying the selected
              # libraries. Either takes a list, or a function of `agdaPackages`,
              # whose libraries are built with the same Agda version.
              withPackages =
                selection: wrapped [ "--library-file=${agdaPackages.mkLibraryFile selection}" ];
            in
            wrapped [ ] // { inherit unwrapped withPackages; };
        in
        {
          inherit unwrapped;
          agda-mcp = frontEnd "agda-mcp";
          agdai = frontEnd "agdai";
        };
    in
    {
      # Adds `agda-mcp` and `agdai` built against the consumer's own Agda, so
      # that they read the interface files of the consumer's `agdaPackages`.
      overlays.default =
        final: _:
        let
          frontEnds = frontEndsWith final final.haskellPackages final.agdaPackages;
        in
        {
          inherit (frontEnds) agda-mcp agdai;
        };
    }
    // flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = nixpkgs.legacyPackages.${system};

        # The default builds against nixpkgs' own Agda, which cache.nixos.org
        # holds together with its `agdaPackages`.
        frontEnds = frontEndsWith pkgs pkgs.haskellPackages pkgs.agdaPackages;

        # Agda 2.9.0, until nixpkgs has it.
        haskellPackages_2_9 = pkgs.haskellPackages.override {
          overrides = self: _: {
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
          };
        };
        # Agda libraries carry interface files built by the Agda that built
        # them, so they have to come from the same Agda as ours.
        agdaPackages_2_9 = pkgs.agdaPackages.override { inherit (haskellPackages_2_9) Agda; };
        frontEnds_2_9 = frontEndsWith pkgs haskellPackages_2_9 agdaPackages_2_9;
      in
      {
        packages = {
          default = frontEnds.agda-mcp;
          inherit (frontEnds) agda-mcp agdai;
          # The Agda the servers link, with `withPackages`, so that a
          # consumer's own Agda reads the same interface files.
          agda = pkgs.agdaPackages.agda;

          agda-mcp-agda_2_9 = frontEnds_2_9.agda-mcp;
          agdai-agda_2_9 = frontEnds_2_9.agdai;
          agda-agda_2_9 = agdaPackages_2_9.agda;
        };

        # Agda libraries built with each variant's Agda.
        legacyPackages = {
          inherit (pkgs) agdaPackages;
          agdaPackages-agda_2_9 = agdaPackages_2_9;
        };

        checks = {
          ${packageName} = frontEnds.unwrapped;
          "${packageName}-agda_2_9" = frontEnds_2_9.unwrapped;
        };

        devShells =
          let
            devShell =
              haskellPackages: unwrapped: agdaPackages:
              (withDependencies haskellPackages).shellFor {
                packages = _: [ unwrapped ];

                AGDA_MCP_STDLIB = agdaPackages.standard-library;

                buildInputs = [
                  pkgs.cabal-install
                  pkgs.haskell-language-server
                  pkgs.fourmolu
                ];
              };
          in
          {
            default = devShell pkgs.haskellPackages frontEnds.unwrapped pkgs.agdaPackages;
            agda_2_9 = devShell haskellPackages_2_9 frontEnds_2_9.unwrapped agdaPackages_2_9;
          };
      }
    );
}

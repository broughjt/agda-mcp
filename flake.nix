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
    {
      nixpkgs,
      flake-utils,
      agda,
      ...
    }:
    let
      # The current nixpkgs has jsonrpc 0.2.0.0 and mcp-server 0.2.0.2, but we
      # need the mcp-server 0.3 API.
      withDependencies =
        haskellPackages:
        haskellPackages.extend (
          self: _: {
            jsonrpc = self.callHackageDirect {
              pkg = "jsonrpc";
              ver = "0.2.1.0";
              sha256 = "sha256-Yq7+ZGyazdN+KfJQIE8F4CZRQ87+f2iOJg2ma1+ZefE=";
            } { };
            mcp-server = self.callHackageDirect {
              pkg = "mcp-server";
              ver = "0.3.0.2";
              sha256 = "sha256-cSMLff+KPdMXHBSx/Mq8jQDidJJ2jkrulQIMa2ZhGYI=";
            } { };
          }
        );

      # Build `agda-mcp` and `agdai` against the Agda in the package set and add
      # those to the package set.
      overlay =
        final: _:
        let
          unwrapped =
            final.lib.pipe ((withDependencies final.haskellPackages).callCabal2nix "agda-mcp" ./. { })
              (
                with final.haskell.lib.compose;
                [
                  # Set AGDA_MCP_STDLIB for the test suite.
                  (overrideCabal (drv: {
                    preCheck = (drv.preCheck or "") + ''
                      export AGDA_MCP_STDLIB=${final.agdaPackages.standard-library}
                    '';
                  }))
                  # Keep GHC and Haskell libraries out of the frontend closures
                  # and turn off library profiling.
                  justStaticExecutables
                ]
              );

          frontEnd =
            name: wrappers:
            let
              wrapped =
                agdaArguments:
                final.runCommand name
                  {
                    nativeBuildInputs = [ final.makeWrapper ];
                    meta.mainProgram = name;
                  }
                  ''
                    mkdir -p $out/bin
                    ${wrappers (final.lib.escapeShellArg (final.lib.escapeShellArgs agdaArguments))}
                  '';
            in
            wrapped [ ]
            // {
              inherit unwrapped;
              withPackages =
                selection: wrapped [ "--library-file=${final.agdaPackages.mkLibraryFile selection}" ];
            };
        in
        {
          agda-mcp = frontEnd "agda-mcp" (agdaArguments: ''
            cp ${unwrapped}/bin/agda-mcp $out/bin
            wrapProgram $out/bin/agda-mcp \
              --add-flags ${agdaArguments}
          '');
          agdai = frontEnd "agdai" (agdaArguments: ''
            cp ${unwrapped}/bin/agdai ${unwrapped}/bin/agdai-daemon $out/bin
            wrapProgram $out/bin/agdai-daemon \
              --add-flags ${agdaArguments}
            wrapProgram $out/bin/agdai \
              --prefix PATH : $out/bin
          '');
        };

      agda_2_9 = import ./nix/agda_2_9.nix agda;
    in
    {
      overlays = {
        default = overlay;
        # Replaces the package set's Agda with 2.9.0 until nixpkgs has it.
        agda_2_9 = agda_2_9;
      };
    }
    // flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = nixpkgs.legacyPackages.${system}.extend overlay;
        pkgs_2_9 = pkgs.extend agda_2_9;

        devShell =
          pkgs:
          (withDependencies pkgs.haskellPackages).shellFor {
            packages = _: [ pkgs.agda-mcp.unwrapped ];

            AGDA_MCP_STDLIB = pkgs.agdaPackages.standard-library;

            buildInputs = [
              pkgs.cabal-install
              pkgs.haskell-language-server
              pkgs.fourmolu
            ];
          };
      in
      {
        packages = {
          default = pkgs.agda-mcp;
          inherit (pkgs) agda-mcp agdai;

          agda-mcp-agda_2_9 = pkgs_2_9.agda-mcp;
          agdai-agda_2_9 = pkgs_2_9.agdai;
        };

        checks = {
          agda-mcp = pkgs.agda-mcp.unwrapped;
          agda-mcp-agda_2_9 = pkgs_2_9.agda-mcp.unwrapped;
        };

        devShells = {
          default = devShell pkgs;
          agda_2_9 = devShell pkgs_2_9;
        };
      }
    );
}

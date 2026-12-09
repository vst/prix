{
  description = "prix - Value-First Work Planning";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";
    flake-parts.url = "github:hercules-ci/flake-parts";
  };

  outputs = inputs@{ flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = inputs.nixpkgs.lib.systems.flakeExposed;

      perSystem = { pkgs, ... }:
        let
          ## Load readYAML helper:
          readYAML = pkgs.callPackage ./nix/read-yaml.nix { };

          ## Read package information:
          package = readYAML ./package.yaml;

          ## Build individual scripts:
          gh-prix-project-config = pkgs.callPackage ./scripts/gh-prix-project-config { };
          gh-prix-project-item-list = pkgs.callPackage ./scripts/gh-prix-project-item-list { };

          ## Build a list of all scripts:
          scripts = [
            gh-prix-project-config
            gh-prix-project-item-list
          ];

          ## Runtime dependencies required by the final packaged executable.
          packageRuntimeInputs = [
            pkgs.coreutils
            pkgs.gh
          ];

          ## Get our Haskell:
          thisHaskell = pkgs.haskellPackages.override {
            overrides = hself: _hsuper: {
              ${package.name} = hself.callCabal2nix package.name ./. { };
            };
          };

          ## Prepare dev-test-build script:
          dev-test-build = pkgs.writeShellApplication {
            name = "cabal-dev-test-build";
            text = builtins.readFile ./nix/dev-test-build.sh;
            runtimeInputs = [ pkgs.bash pkgs.bc pkgs.moreutils ];
          };

          ## Prepare Nix shell:
          thisShell = thisHaskell.shellFor {
            ## Define packages for the shell:
            packages = p: [ p.${package.name} ];

            ## Enable Hoogle:
            withHoogle = false;

            ## Build inputs for development shell:
            buildInputs = scripts ++ [
              ## Haskell related build inputs:
              # thisHaskell.apply-refact  ## TODO: Re-enable once we switch to a newer GHC that supports it.
              thisHaskell.cabal-fmt
              thisHaskell.cabal-install
              thisHaskell.cabal2nix
              thisHaskell.fourmolu
              thisHaskell.haskell-language-server
              thisHaskell.hlint
              thisHaskell.hpack
              thisHaskell.stan
              thisHaskell.weeder

              ## Our development scripts:
              dev-test-build

              ## Other build inputs for various development requirements:
              pkgs.docker-client
              pkgs.git
              pkgs.nil
              pkgs.nixpkgs-fmt
              pkgs.prettier
              pkgs.upx
            ];
          };

          thisPackage = pkgs.haskell.lib.justStaticExecutables (
            thisHaskell.${package.name}.overrideAttrs (oldAttrs: {
              nativeBuildInputs = (oldAttrs.nativeBuildInputs or [ ]) ++ [
                pkgs.git
                pkgs.makeWrapper
                pkgs.ronn
              ];

              postFixup = (oldAttrs.postFixup or "") + ''
                wrapProgram $out/bin/${package.name} --prefix PATH : ${pkgs.lib.makeBinPath (scripts ++ packageRuntimeInputs)}
              '';
            })
          );

          thisDocker = pkgs.dockerTools.buildImage {
            name = "${package.name}";
            tag = "v${package.version}";
            created = "now";

            copyToRoot = pkgs.buildEnv {
              name = "image-root";
              paths = [ pkgs.cacert ];
              pathsToLink = [ "/etc" ];
            };

            runAsRoot = ''
              #!${pkgs.runtimeShell}
              ${pkgs.dockerTools.shadowSetup}
              groupadd -r users
              useradd -r -g users patron
            '';

            config = {
              User = "patron";
              Entrypoint = [ "${thisPackage}/bin/${package.name}" ];
              Cmd = null;
            };
          };
        in
        {
          ## Project packages output:
          packages = {
            "${package.name}" = thisPackage;
            docker = thisDocker;
            default = thisPackage;
          };

          ## Project development shell output:
          devShells = {
            default = thisShell;
          };
        };
    };
}

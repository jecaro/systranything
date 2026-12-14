{
  inputs.nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";
  inputs.haskell-ci-src = {
    url = "github:haskell-CI/haskell-ci";
    flake = false;
  };
  outputs = { self, haskell-ci-src, nixpkgs }:
    let
      supportedSystems = [ "x86_64-linux" "x86_64-darwin" ];

      forAllSystems = f: nixpkgs.lib.genAttrs supportedSystems (system: f system);

      nixpkgsFor = forAllSystems (system: import nixpkgs {
        inherit system;
        overlays = [ self.overlay ];
      });

    in
    {
      overlay = (final: prev:
        {
          systranything = prev.haskellPackages.callCabal2nix
            "systranything" ./.
            { };
        });

      packages = forAllSystems
        (system:
          {
            systranything = nixpkgsFor.${system}.systranything;
          });

      defaultPackage = forAllSystems
        (system:
          self.packages.${system}.systranything
        );

      checks = self.packages;

      devShells = forAllSystems
        (system:
          let
            pkgs = nixpkgsFor.${system};

            # haskell-ci needs a newer Cabal-syntax than the one shipped with GHC
            Cabal-syntax = pkgs.haskellPackages.Cabal-syntax_3_18_1_0;

            cabal-install-parsers = pkgs.haskell.lib.dontCheck (
              pkgs.haskell.lib.doJailbreak (
                pkgs.haskellPackages.callCabal2nix
                  "cabal-install-parsers"
                  "${haskell-ci-src}/cabal-install-parsers"
                  { inherit Cabal-syntax; }
              ));
            haskell-ci =
              pkgs.haskell.lib.doJailbreak (
                (pkgs.haskellPackages.callCabal2nix
                  "haskell-ci"
                  haskell-ci-src
                  {
                    inherit Cabal-syntax cabal-install-parsers;
                  }).overrideAttrs (oldAttrs: {
                  # Being behind a flag makes the failbreaking not working
                  postPatch = oldAttrs.postPatch or "" + ''
                    substituteInPlace haskell-ci.cabal --replace "ShellCheck ==0.10.0" "ShellCheck"
                  '';
                })
              );
          in
          {
            # Default shell for development
            default = pkgs.haskellPackages.shellFor {
              packages = p: [ self.packages.${system}.systranything ];
              withHoogle = true;
              buildInputs = [
                haskell-ci
                pkgs.haskellPackages.cabal-install
                pkgs.haskellPackages.ghcid
                pkgs.haskellPackages.haskell-language-server
                pkgs.zenity
              ];
            };
          } //
          # Additional shells for the compiler versions we support
          pkgs.lib.attrsets.genAttrs [ "ghc9103" "ghc9124" "ghc9142" ] (
            ghc: pkgs.haskell.packages.${ghc}.shellFor {
              # No package in scope. One need to call `cabal update` and start
              # for here.
              packages = p: [ ];
              buildInputs = [
                pkgs.haskellPackages.cabal-install

                # dependencies of haskell-gi and the ayatana bindings
                pkgs.gobject-introspection
                pkgs.gtk3
                pkgs.lerc
                pkgs.libayatana-appindicator
                pkgs.libdatrie
                pkgs.libdeflate
                pkgs.libepoxy
                pkgs.libselinux
                pkgs.libsepol
                pkgs.libsysprof-capture
                pkgs.libthai
                pkgs.libwebp
                pkgs.libxdmcp
                pkgs.libxkbcommon
                pkgs.libxtst
                pkgs.pcre2
                pkgs.pkg-config
                pkgs.systemd
                pkgs.util-linux
                pkgs.xz
                pkgs.zstd
              ];
            }
          )
        );
    };
}




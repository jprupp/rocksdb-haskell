{
  description = "rocksdb-haskell built with Nix, for its tests and documentation";

  # The binary cache of the project, named in every flake of jprupp's
  # Haskell packages. Nix takes these settings only from a user that the
  # machine trusts and who accepts them, or from nix.conf (haskoin-store's
  # docs/nix.md, "The binary cache for development").
  nixConfig = {
    extra-substituters = [ "https://packages.haskoin.com/nix" ];
    extra-trusted-public-keys = [ "packages.haskoin.com-1:CAHD+6SfMfX9ecXXerqQDPUqBn/xLzjcTqecq9eI/eg=" ];
  };

  inputs = {
    # the nixpkgs of haskoin-store's flake, so that both share their builds
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
  };

  outputs = { self, nixpkgs }:
    let
      inherit (nixpkgs) lib;
      # x86_64-linux is the one built and tested; aarch64-linux evaluates
      systems = [ "x86_64-linux" "aarch64-linux" ];
      perSystem = lib.genAttrs systems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          hl = pkgs.haskell.lib.compose;
          # what nixpkgs lacks of stack.yaml, and the package itself
          overlay = final: prev:
            let
              hackage = pkg: ver: sha256: final.callHackageDirect { inherit pkg ver sha256; } { };
              # a revision of Hackage: the hash of the revised .cabal
              revised = revision: cabal: hl.overrideCabal { inherit revision; editedCabalFile = cabal; };
              c = { };
            in {
              # Nix runs the tests of the package in its build (doCheck, the
              # default of nixpkgs). The source is only what the build and the
              # tests read, so that a change of the README builds nothing.
              rocksdb-haskell-jprupp = final.callCabal2nix "rocksdb-haskell-jprupp" testSource c;
            };
          librarySource = lib.fileset.toSource {
            root = ./.;
            fileset = lib.fileset.unions [
              ./rocksdb-haskell-jprupp.cabal
              ./LICENSE
              ./src
              ./cbits
            ];
          };
          # and the tests
          testSource = lib.fileset.toSource {
            root = ./.;
            fileset = lib.fileset.unions [
              (lib.fileset.fromSource librarySource)
              ./test
            ];
          };
          hs = pkgs.haskellPackages.extend overlay;

          cabalTools = [ ];
          cabalRepository = pkgs.runCommand "cabal-repository" { nativeBuildInputs = [ pkgs.cabal-install ]; } ''
            mkdir "$out"
            ${lib.concatMapStrings (tool: ''
              cp ${tool.src} "$out/${tool.pname}-${tool.version}.tar.gz"
            '') cabalTools}
            # Cabal writes the cache of the folder at its first use: here, while it can
            export HOME="$TMPDIR"
            printf 'repository nix-store\n  url: file+noindex://%s\n' "$out" > "$HOME/config"
            cabal --config-file="$HOME/config" list --simple-output > /dev/null
            test -e "$out/noindex.cache"
          '';
        in {
          packages = {
            rocksdb-haskell-jprupp = hs.rocksdb-haskell-jprupp;
            default = hs.rocksdb-haskell-jprupp;
          };
          # `nix flake check` builds the package, so it runs the tests
          checks.default = hs.rocksdb-haskell-jprupp;
          # `nix develop`, and `haskell-dev --nix`: GHC with the
          # dependencies of the package and of its tests from the package
          # set above, and the tools to build and format it with Cabal.
          # Cabal's configuration there names no Hackage, so Cabal
          # downloads nothing: its one repository is a folder of the Nix
          # store with the source of each tool of build-tool-depends,
          # which Cabal builds itself.
          devShells.default = hs.shellFor {
            packages = p: [ p.rocksdb-haskell-jprupp ];
            nativeBuildInputs = [
              pkgs.cabal-install
              pkgs.hpack
              pkgs.haskell-language-server
              pkgs.hlint
              pkgs.ormolu
            ];
            shellHook = ''
              export CABAL_CONFIG=${pkgs.writeText "cabal.config" ''
                repository nix-store
                  url: file+noindex://${cabalRepository}
              ''}
            '';
          };
        });
    in {
      packages = lib.mapAttrs (_: s: s.packages) perSystem;
      checks = lib.mapAttrs (_: s: s.checks) perSystem;
      devShells = lib.mapAttrs (_: s: s.devShells) perSystem;
    };
}

{
  description = "A basic flake with a shell";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    nixpkgs-for-ghc.url = "github:NixOS/nixpkgs/ebe4301cbd8f81c4f8d3244b3632338bbeb6d49c";
    # 9189ac18287c599860e878e905da550aa6dec1cd
    flake-utils.url = "github:numtide/flake-utils";
    atcoder-tui = {
      url = "github:toyboot4e/atcoder-tui";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    tj.url = "github:toyboot4e/tj";
  };

  outputs =
    { nixpkgs, nixpkgs-for-ghc, flake-utils, atcoder-tui, tj, ... }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = import nixpkgs { inherit system; };
        ghc-pkgs = import nixpkgs-for-ghc { inherit system; };
      in
      {
        devShells.default =
          with pkgs;
          mkShell {
            buildInputs = [
              pkg-config
              stack
              cabal-install
              llvmPackages.bintools
            ];

            packages = [
              atcoder-tui.packages.${system}.default
              bun
              just
              tj.packages.${system}.default

              # TODO: needed?
              python312Packages.selenium
              python312Packages.pyaml
              python312Packages.importlab
              # python312Packagesz.sxsdiff # for oj side-by-side diff
              # nodejs

              hlint
              ghc-pkgs.haskell.compiler.ghc984
              (ghc-pkgs.haskell-language-server.override { supportedGhcVersions = [ "984" ]; })
              ghc-pkgs.haskell.packages.ghc984.cabal-fmt
              ghc-pkgs.haskell.packages.ghc984.doctest
              haskellPackages.hoogle
              haskellPackages.ghcid
              haskellPackages.ghcide
              haskellPackages.ghci-dap
              haskellPackages.haskell-dap
              haskellPackages.haskell-debug-adapter
              haskellPackages.implicit-hie
            ];
          };
      }
    );
}

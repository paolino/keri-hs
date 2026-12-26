{ pkgs }:
let
  # ram, which crypton 1.1 works with, is newer than the tools are
  indexState = "2026-04-01T00:00:00Z";
  toolIndexState = "2026-02-01T00:00:00Z";
  project = pkgs.haskell-nix.cabalProject' {
    src = ../.;
    compiler-nix-name = "ghc984";
    index-state = indexState;
    shell = {
      tools = {
        cabal = { index-state = toolIndexState; };
        cabal-fmt = { index-state = toolIndexState; };
        haskell-language-server = { index-state = toolIndexState; };
        hoogle = { index-state = toolIndexState; };
        fourmolu = { index-state = toolIndexState; };
        hlint = { index-state = toolIndexState; };
      };
      buildInputs = with pkgs; [ just nixfmt-classic ];
    };
  };
  flake = project.flake { };
in {
  packages = flake.packages;
  devShells.default = project.shell;
}

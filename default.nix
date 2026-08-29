{ system ? builtins.currentSystem
}:

let nix-haskell = import ./dep/nix-haskell { inherit system; };
    project = (nix-haskell {
      name = "prim-uniq";
      src = ./.;
    }).project.haskell-nix;

in project // {
  prim-uniq = project.hsPkgs.prim-uniq.components.library;
}

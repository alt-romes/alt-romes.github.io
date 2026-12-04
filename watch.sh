#!/bin/sh

nix shell --impure --expr '
  with import (builtins.getFlake "nixpkgs") {};
  [ cabal-install
    (haskellPackages.ghcWithPackages (p: with p; [
      hakyll hakyll-images pandoc skylighting clay blaze-html blaze-markup
      yaml haskeline
    ]))
  ]' --command cabal run control-site -- watch --port 25565 --host 0.0.0.0

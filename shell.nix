let
  pkgs = import <nixpkgs> {};
  highs = pkgs.callPackage ./highs.nix {debug = false;};
in
pkgs.mkShell {
  nativeBuildInputs = (with pkgs; [
    highs
    gmp
    pkg-config
    zlib
    gcc
    perl
  ]);
}

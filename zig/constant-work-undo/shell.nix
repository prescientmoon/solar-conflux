let
  sources = import ./npins;
in
{ pkgs ? import sources.nixpkgs {} }:
let
  inherit (pkgs) lib;
in
pkgs.mkShell rec {
  nativeBuildInputs = [
    pkgs.npins
    pkgs.zig
  ];

  buildInputs = [
    pkgs.libGL
    pkgs.libxkbcommon
    pkgs.libxi
    pkgs.libx11
    pkgs.libxrandr
    pkgs.libxinerama
    pkgs.libxcursor
    pkgs.wayland
    pkgs.glfw
  ];

  LD_LIBRARY_PATH = lib.makeLibraryPath buildInputs;
}

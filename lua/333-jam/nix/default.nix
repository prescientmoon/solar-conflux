{ pkgs ? import <nixpkgs> {} }:
let
  inherit (pkgs) lib;
in
lib.fix (self: {
  love-windows = pkgs.callPackage (import ./love-windows.nix) {};
  love-web-builder = pkgs.python3Packages.callPackage ./love-web-builder.nix { };

  game-love = pkgs.callPackage (import ./game-love.nix) {};

  game-web = pkgs.callPackage (import ./game-web.nix) {
    inherit (self) game-love love-web-builder;
  };

  game-windows = pkgs.callPackage (import ./game-windows.nix) {
    inherit (self) game-love love-windows;
  };

  itch-push = pkgs.callPackage (import ./itch-push.nix) {
    inherit (self) game-love game-windows game-web;
  };

  shell = pkgs.mkShell {
    packages = [ pkgs.love pkgs.butler pkgs.python3 ];
  };
})

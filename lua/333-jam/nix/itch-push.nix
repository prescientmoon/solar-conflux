{ stdenv, lib, writeShellScript, game-love, game-windows, game-web }:
let
  name = game-love.name;
  user = "prescientmoon";
  game = "${user}/${name}";

  soundtrack = lib.fileset.toSource {
    root = ../music;
    fileset = lib.fileset.unions [ ../music ];
  };

  aseprite-assets = lib.fileset.toSource {
    root = ../aseprite;
    fileset = lib.fileset.unions [ ../aseprite ];
  };

  source-code = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../main.lua
      ../conf.lua
      ../scripts
      ../nix
      ../libs
    ];
  };
in
writeShellScript "${name}-itch-push" ''
  set -euo pipefail

  tmp=$(mktemp -d)
  trap exiting exit
  function exiting() { rm -rf tmp; exit; }

  butler push ${game-windows} ${game}:windows
  butler push ${game-web} ${game}:web

  cp ${game-love} $tmp/${name}.love
  butler push $tmp/${name}.love ${game}:love

  butler push ${source-code} ${game}:source
  butler push ${soundtrack} ${game}:soundtrack
  butler push ${aseprite-assets} ${game}:graphics
''

{ stdenv, game-love, love-web-builder }:
let
  name = game-love.name;
in
stdenv.mkDerivation {
  name = "${name}-web";
  dontUnpack = true;

  nativeBuildInputs = [ love-web-builder ];

  buildPhase = ''
    mem="33554432" # 1024 * 1024 * 32
    love-web-builder ${game-love} $out -m $mem --name "${name}"
    chmod -R +w $out
  '';
}

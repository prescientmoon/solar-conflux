{ stdenv, game-love, love-windows }:
let
  name = game-love.name;
in
stdenv.mkDerivation {
  name = "${name}-windows";
  dontUnpack = true;

  buildPhase = ''
    cp -r ${love-windows} $out
    chmod -R +w $out

    cat $out/love.exe ${game-love} > $out/${name}.exe
    rm $out/readme.txt $out/changes.txt
    rm $out/game.ico $out/love.ico
    rm $out/love.exe $out/lovec.exe
    mv $out/{,love2d-}license.txt
  '';
}

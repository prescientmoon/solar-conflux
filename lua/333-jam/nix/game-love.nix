{ stdenv, lib, zip }:

stdenv.mkDerivation rec {
  name = "threesweeper";

  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../main.lua
      ../conf.lua
      ../scripts
      ../fonts
      ../sfx
      ../music
      ../sprites
      ../libs
    ];
  };

  nativeBuildInputs = [ zip ];

  buildPhase = ''
    archive="/tmp/${name}.zip"
    cd $src
    zip -9 $archive -r .
    mv $archive $out
  '';
}

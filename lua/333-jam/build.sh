#!/usr/bin/env bash
rm -rf dist
mkdir dist
zip -9 dist/threesweeper.love \
	main.lua \
	scripts/*.lua \
	fonts/*.ttf \
	sfx/*.wav \
	music/*.mp3 \
	sprites/*.png \
	libs/*.lua 

chmod -R +w dist

# @ts: { pkgs: Pkgs }
{ pkgs ? import <nixpkgs> { }, ... }:

with pkgs;

stdenvNoCC.mkDerivation rec {
  pname = "rex";
  version = "1.0.0-2275";

  src = fetchurl {
    url = "https://dl.superlogical.com/public/rex-app/stable/Rex-${version}.dmg";
    hash = "sha256-bDkZ7sG1zKglqY/LvMSTadlmOuCRzz7IHbShTUCkbb0=";
  };

  nativeBuildInputs = [ _7zz ];

  sourceRoot = "Rex";

  # Stripping or fixing up would invalidate the app's code signature.
  dontFixup = true;

  installPhase = ''
    mkdir -p $out/Applications $out/bin
    cp -R Rex.app $out/Applications/
    ln -s "$out/Applications/Rex.app/Contents/Helpers/Rex Server.rex/Contents/MacOS/rex" $out/bin/rex
  '';

  meta = with lib; {
    description = "Terminal with a multiplexer server, built on libghostty";
    homepage = "https://www.superlogical.com/rex";
    license = licenses.unfree;
    mainProgram = "rex";
    platforms = platforms.darwin;
  };
}

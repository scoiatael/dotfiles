# @ts: Pkgs
# Prebuilt static binaries from upstream releases; not in nixpkgs.
{
  lib,
  stdenv,
  fetchurl,
  ...
}:

let
  version = "0.47.1";

  target = {
    x86_64-linux = "x86_64-unknown-linux-musl";
    aarch64-linux = "aarch64-unknown-linux-musl";
    x86_64-darwin = "x86_64-apple-darwin";
    aarch64-darwin = "aarch64-apple-darwin";
  };

  hashes = {
    x86_64-linux = "787dc51e2b7fb9cbda04f70f44cb4d612959a6dc7deef8404de65fc05ba81a89";
    aarch64-linux = "638fec68d00642b3755f70a678ba069efb84380d9448913594c5ab87c12e4d66";
    x86_64-darwin = "c3ab1660dba6535dd88e422ea6269f387d27cc8966b95b4ae43a7a50cbad5647";
    aarch64-darwin = "547157810688b982497e9bdb3f9989694af3d2cb298951964cdcb6f6d63ff61e";
  };

  system = stdenv.hostPlatform.system;
  supported = target ? ${system};

  url =
    assert supported;
    "https://github.com/bos/jj-musubi/releases/download/v${version}/jj-musubi-${version}-${target.${system}}.tar.gz";
in
stdenv.mkDerivation {
  pname = "musubi";
  inherit version;

  src = fetchurl {
    inherit url;
    sha256 =
      assert supported;
      hashes.${system};
  };
  sourceRoot = ".";

  dontConfigure = true;
  dontBuild = true;

  installPhase = ''
    runHook preInstall
    install -Dm555 jj-musubi-*/musubi $out/bin/musubi
    runHook postInstall
  '';

  meta = {
    description = "jj-musubi: distributed workspaces for jj";
    homepage = "https://www.serpentine.com/software/jj-musubi/";
    mainProgram = "musubi";
    platforms = lib.platforms.linux ++ lib.platforms.darwin;
  };
}

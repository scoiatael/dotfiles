# @ts: Pkgs
# nixpkgs ships 0.1.6; 0.2.0 adds post-quantum hybrid keys and multi-key setup.
{ lib, yubikey-agent, fetchFromGitHub }:

yubikey-agent.overrideAttrs (finalAttrs: _: {
  version = "0.2.0";
  src = fetchFromGitHub {
    owner = "FiloSottile";
    repo = "yubikey-agent";
    rev = "v${finalAttrs.version}";
    hash = "sha256-YIIw2pqEoG1jZs9uQfhaXM5Tfj6aXTIrpQ4UrAbY/nY=";
  };
  vendorHash = "sha256-yPzy0r5ogxSE6A433OalqcGVuEvtLm+Vn2fRSXfWdk4=";
})

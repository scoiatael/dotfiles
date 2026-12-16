# @ts: Pkgs
# nixpkgs lags behind; Sprites 2 needs flyctl >= 0.5.34.
{ lib, flyctl, buildGoModule }:

let
  version = "0.5.35";
in
flyctl.override {
  buildGoModule =
    args:
    buildGoModule (
      args
      // {
        inherit version;
        src = args.src.override {
          rev = "v${version}";
          hash = "sha256-vCR8/ai1onoPkvvB3JXfx9aYLtfaqIN44HqfjNbRpTY=";
        };
        vendorHash = "sha256-PpLK3rdHEB7ZS7bpupkPORPDOVFss7Q1pE6eUAhWQTA=";
        ldflags = map (lib.replaceStrings [ args.version ] [ version ]) args.ldflags;
        doCheck = false;
      }
    );
}

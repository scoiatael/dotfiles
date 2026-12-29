{
  lib,
  inputs,
  ...
}:
{
  flake.packages = lib.genAttrs lib.systems.flakeExposed (
    system:
    let
      pkgs = inputs.nixpkgs.legacyPackages.${system};
      tree = pkgs.lib.filesystem.packagesFromDirectoryRecursive {
        callPackage = lib.callPackageWith (pkgs // { inherit inputs; });
        directory = ../packages;
      };
    in
    lib.filterAttrs (_: lib.meta.availableOn pkgs.stdenv.hostPlatform) (
      lib.mapAttrs (_: { default, ... }: default) (
        lib.filterAttrs (_: attrs: builtins.hasAttr "default" attrs) tree
      )
    )
  );
}

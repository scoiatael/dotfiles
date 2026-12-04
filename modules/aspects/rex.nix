{
  den,
  dotfiles,
  ...
}:
{
  den.aspects.rex = {
    includes = [
      (den.batteries.unfree [
        "rex"
      ])
    ];
    homeManager =
      { pkgs, lib, ... }:
      let
        rex = pkgs.callPackage ../../packages/rex { };
      in
      {
        home.packages = [ rex ];
        xdg.configFile."rex/init.lua" = {
          source = dotfiles.config."rex/init.lua";
          # Rex does not watch its config; the reload fails harmlessly when no server is running.
          onChange = ''
            ${lib.getExe rex} config reload || true
          '';
        };
      };
  };
}

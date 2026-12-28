{
  den,
  inputs,
  ...
}:

{
  den.aspects.opencode = {
    homeManager =
      { pkgs, ... }:
      let
        inherit (inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}) opencode2;
      in
      {
        home.packages = [ opencode2 ];
      };
  };
}

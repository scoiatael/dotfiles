{ den, ... }:
{
  den.aspects.kagi.includes = [ den.aspects.mcp ];

  # Each host provides the key as a sops dotenv secret at secretPath; the
  # companion launchers export it before entering nono, which cannot read it.
  den.aspects.kagi.homeManager =
    {
      pkgs,
      lib,
      self',
      ...
    }:
    let
      secretPath = "/run/secrets/kagimcp.env";
    in
    {
      programs.mcp.servers.kagi.command = toString (
        pkgs.writeShellScript "kagimcp" ''
          if [ -z "''${KAGI_API_KEY:-}" ]; then
            set -a
            source ${secretPath}
            set +a
          fi
          # fastmcp's startup update check reads its data dir, which the companions' nono sandbox denies.
          export FASTMCP_CHECK_FOR_UPDATES=off
          export FASTMCP_HOME="''${TMPDIR:-/tmp}/fastmcp"
          exec ${lib.getExe' self'.packages.kagimcp "kagimcp"}
        ''
      );
    };
}

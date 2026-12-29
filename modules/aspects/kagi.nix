{ den, ... }:
{
  den.aspects.kagi.includes = [ den.aspects.mcp ];

  den.aspects.kagi.homeManager =
    { ... }:
    {
      programs.mcp.servers.kagi = {
        url = "https://mcp.kagi.com/mcp";
        headers.Authorization = "Bearer \${KAGI_API_KEY}";
      };
    };
}

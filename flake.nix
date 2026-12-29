{
  description = "shinycoro: Persistent coroutines for shiny";

  inputs = {
    nullkomma.url = "https://flakehub.com/f/dataheld/nullkomma/0.1.*";
    nixpkgs.follows = "nullkomma/nixpkgs";
    maxheld = {
      url = "https://flakehub.com/f/dataheld/maxheld/0.1.*";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    inputs:
    inputs.nullkomma.lib.mkFlake { inherit inputs; } {
      nullkomma.brand = inputs.maxheld;
      nullkomma.cloudflareSite = {
        enable = true;
        domain = "maxheld.de";
        name = "shinycoro";
      };
      nullkomma.r.enable = true;
      nullkomma.r.shiny = {
        enable = true;
        function = "hello";
      };
      nullkomma.r.pkgdown.brand.enable = true;
      # Adopts the Worker deployed before cloudflare_worker; drop after one deploy.
      perSystem.terranix.terranixConfigurations.deploy.modules = [
        {
          import = [
            {
              to = "cloudflare_worker.site";
              id = "\${var.account_id}/shinycoro";
            }
          ];
        }
      ];
    };
}

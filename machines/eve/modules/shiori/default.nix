{ config, ... }:
{
  services.shiori.enable = true;
  services.shiori.port = 4378;
  services.shiori.environmentFile = config.services.bunker-creds.files.shiori-env.path;
  services.bunker-creds.files.shiori-env = {
    credentials = [ "env@shiori" ];
    restartUnits = [ "shiori" ];
  };
  services.shiori.databaseUrl = "postgres:///shiori?host=/run/postgresql";

  services.postgresql.ensureDatabases = [ "shiori" ];
  services.postgresql.ensureUsers = [
    {
      name = "shiori";
      ensureDBOwnership = true;
    }
  ];
  services.nginx.virtualHosts."shiori.thalheim.io" = {
    useACMEHost = "thalheim.io";
    forceSSL = true;
    locations."/".proxyPass = "http://localhost:4378";
  };
}

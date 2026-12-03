{
  config,
  pkgs,
  self,
  ...
}:
{
  imports = [ self.inputs.punchcard.nixosModules.punchcard ];

  services.punchcard = {
    enable = true;
    package = self.inputs.punchcard.packages.${pkgs.stdenv.hostPlatform.system}.punchcard;
    port = 3009;
    database.type = "postgresql";
    oidc = {
      issuerUrl = "https://auth.thalheim.io";
      clientId = "punchcard";
      redirectUrl = "https://punchcard.thalheim.io/callback";
    };
    environmentFile = config.services.bunker-creds.files.punchcard-env.path;
  };
  services.bunker-creds.files.punchcard-env = {
    credentials = [ "env@punchcard" ];
    restartUnits = [ "punchcard" ];
  };

  services.nginx.virtualHosts."punchcard.thalheim.io" = {
    useACMEHost = "thalheim.io";
    forceSSL = true;
    locations."/".extraConfig = ''
      proxy_pass http://localhost:3009;
      proxy_set_header Host $host;
      proxy_set_header X-Real-IP $remote_addr;
      proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
      proxy_set_header X-Forwarded-Proto $scheme;
    '';
  };
}

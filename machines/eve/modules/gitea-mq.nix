# gitea-mq merge queue, GitHub backend only.
#
# Dashboard / webhook: https://mq.thalheim.io
# GitHub App webhook:  https://mq.thalheim.io/webhook/github
#
# The GitHub App is created via https://mic92.github.io/gitea-mq/ and
# installed on the orgs/repos that should be queued. App ID lives in this
# file, the private key and webhook secret come from the secret bunker.
{ self, ... }:
let
  domain = "mq.thalheim.io";
  port = 18980;
in
{
  imports = [ self.inputs.gitea-mq.nixosModules.default ];

  services.gitea-mq = {
    enable = true;
    listenAddr = "127.0.0.1:${toString port}";
    externalUrl = "https://${domain}";

    # GitHub-only instance; the local Gitea is not wired up.
    hideRefFromClients = false;

    # Bors-style batching: test up to 5 queued PRs together, land on green.
    # The GitHub App is already a bypass actor on the gitea-mq ruleset, so no
    # extra push setup is needed.
    batchMax = 5;

    github = {
      appId = 3518559;
      # The App is public so it can be installed on more than one account.
      allowedOwners = [
        "Mic92"
        "tincr"
      ];
      # The .pem that GitHub generates for the app, stored by hand.
      privateKeyFile = "/run/bunker-creds.sock";
      # gitea-mq pushes the webhook secret to the App on startup, so it is
      # never touched in the GitHub UI.
      webhookSecretFile = "/run/bunker-creds.sock";
    };
  };

  # DynamicUser resolves to the unit name, so the peer-auth role must match.
  services.postgresql.ensureDatabases = [ "gitea-mq" ];
  services.postgresql.ensureUsers = [
    {
      name = "gitea-mq";
      ensureDBOwnership = true;
    }
  ];

  services.nginx.virtualHosts.${domain} = {
    useACMEHost = "thalheim.io";
    forceSSL = true;
    locations."/".extraConfig = ''
      proxy_pass http://127.0.0.1:${toString port};
      proxy_set_header Host $host;
      proxy_set_header X-Real-IP $remote_addr;
      proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
      proxy_set_header X-Forwarded-Proto $scheme;
    '';
  };

}

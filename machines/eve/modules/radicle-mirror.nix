# radicle-mirror: mirrors GitHub repositories to the local Radicle node.
#
# Webhook: https://radicle-mirror.thalheim.io/github
#
# The GitHub App is installed on the repos to mirror. App ID lives in this
# file, the private key (GitHub-generated .pem) is stored in the secret bunker by
# hand, webhook secret and Radicle identity key are generated there.
{
  lib,
  pkgs,
  self,
  ...
}:
let
  domain = "radicle-mirror.thalheim.io";
  port = 4128;
  # secrets are root-owned; the DynamicUser service reads them via
  # systemd LoadCredential
  credsDir = "/run/credentials/radicle-mirror.service";
  eva = "z6MkwQTGzGVFjmT54Ustr82rc3bMGkjSjeCXQWgSvNNvVnwa@eva.thalheim.io:8776";
  # Radicle-native repos never arrive via the GitHub webhook, so seed them
  # explicitly for radicle.thalheim.io to serve them.
  nativeRepos = [
    "rad:z2dqRKkK5yu89w3CMX2dVsYrRwvFk" # dotfiles
  ];
in
{
  imports = [ self.inputs.radicle-mirror.nixosModules.default ];

  services.radicle-mirror = {
    enable = true;
    package = self.inputs.radicle-mirror.packages.${pkgs.stdenv.hostPlatform.system}.default;
    addr = "127.0.0.1:${toString port}";
    ghAppId = 4627581;
    delegates = [
      # evo
      "did:key:z6MkjE3BSJn4Y129rhqi5rViSUru8KSBcCQdQcDZq1cnjumw"
      # turing-machine
      "did:key:z6MkhmR4dsLS768DdxDuwydxiwN4nbBxTVfXvu6kpDtS9KUk"
    ];
    allowedOwners = [
      "Mic92"
      "nix-community"
      "numtide"
      "TUM-DSE"
      "krebs"
      "repkgs-org"
    ];
    # Dual-stack: radicle.thalheim.io has an AAAA record.
    p2pListen = [ "[::]:8776" ];
    p2pExternalAddresses = [ "radicle.thalheim.io:8776" ];
    # radicle.thalheim.io serves the mirror's own storage, so links are live
    # immediately after a sync
    explorerUrl = "https://radicle.thalheim.io/nodes/radicle.thalheim.io/{rid}/commits/{sha}";
    p2pConnect = [ eva ];
    mirroredForks = [
      "Mic92/nixpkgs"
      "Mic92/nix-vm-test"
      "Mic92/punchcard"
      "Mic92/nix-1"
    ];
    ghAppKeyPath = "${credsDir}/gh-app-key";
    webhookSecretPath = "${credsDir}/webhook-secret";
    radicleKeyPath = "${credsDir}/radicle-key";
  };

  systemd.services.radicle-mirror.serviceConfig = {
    LoadCredential = [
      # The .pem that GitHub generates for the app, stored by hand.
      "gh-app-key:/run/bunker-creds.sock"
      "webhook-secret:/run/bunker-creds.sock"
      # The identity of the radicle node that pushes the mirrors.
      "radicle-key:/run/bunker-creds.sock"
    ];
    # "-": a failed fetch must not take down the mirror
    ExecStartPost = "-${pkgs.writeShellScript "radicle-mirror-seed" ''
      export RAD_HOME=/var/lib/radicle-mirror/rad
      for _ in $(seq 120); do
        [ -S "$RAD_HOME/node/control.sock" ] && break
        sleep 0.5
      done
      for rid in ${lib.escapeShellArgs nativeRepos}; do
        ${pkgs.radicle-node}/bin/rad seed "$rid" --scope all --no-fetch
        ${pkgs.radicle-node}/bin/rad sync "$rid" --fetch --seed ${lib.escapeShellArg eva}
      done
    ''}";
  };

  # radicle P2P, so peers can fetch from radicle.thalheim.io directly
  networking.firewall.allowedTCPPorts = [ 8776 ];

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

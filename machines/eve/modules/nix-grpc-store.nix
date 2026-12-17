{
  self,
  pkgs,
  ...
}:
let
  # Trust client certs issued by step-ca's OIDC provisioner (see step-ca/default.nix).
  stepCaBundle = pkgs.writeText "step-ca-bundle.pem" ''
    ${builtins.readFile ./step-ca/ca.crt}
    ${builtins.readFile ./step-ca/intermediate.crt}
  '';
in
{
  imports = [ self.inputs.nix-grpc-store.nixosModules.server ];

  # Client cert via OAuth:
  #   step ca certificate joerg@thalheim.io nix-client.crt nix-client.key \
  #     --ca-url https://ca.r --root <(curl -s https://ca.r/ca.crt) --provisioner authelia
  #   nix store info --store 'grpcs://eve.thalheim.io:50051?tls-cert=nix-client.crt&tls-key=nix-client.key'
  services.nix-grpc-daemon = {
    enable = true;
    package = self.inputs.nix-grpc-store.packages.${pkgs.stdenv.hostPlatform.system}.default;
    # Remote builds import unsigned store paths from clients.
    trustClients = true;
    # nix-daemon hands these to tribuchet via external-builders.
    extraSystems = [
      "aarch64-linux"
      "aarch64-darwin"
    ];
    tls = {
      certFile = "/var/lib/acme/thalheim.io/fullchain.pem";
      keyFile = "/var/lib/acme/thalheim.io/key.pem";
      clientCaFile = stepCaBundle;
    };
    # First match wins; hosts with an ACME cert from ca.r (CN = FQDN,
    # forceCN) only get substituter access, my OIDC user cert stays trusted
    # for remote builds.
    accessRules = [
      {
        # Authelia's OIDC subject for joerg@thalheim.io
        cn = "1967320f-21d8-4f96-a7ef-21a08c0b24bb";
        role = "trusted";
      }
      {
        # lassulus@lassul.us
        cn = "9b7eaf81-8f12-4cb5-b1ef-06a936d6d124";
        role = "write";
      }
      {
        cn = "*.thalheim.io";
        role = "read-only";
      }
    ];
    # Lassulus' nixbot; `write` cannot import unsigned paths, so PR builds
    # are fine.
    oidc.providers.lassulus-nixbot = {
      issuer = "https://ci.lassul.us";
      audience = "https://eve.thalheim.io";
      bound_claims = {
        effect = [ "build" ];
        forge = [ "gitea" ];
        repository_owner = [ "lass" ];
      };
      scopes = [ "write" ];
    };
  };

  # ACME certs are group-readable by nginx
  users.users.nix-grpc-daemon.extraGroups = [ "nginx" ];

  networking.firewall.allowedTCPPorts = [ 50051 ];
}

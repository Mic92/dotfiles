# Host keys are made here and not on the host, because the certificate
# needs the public key and a host needs its key before it has network.
# `ship install` puts the key on the host.
{
  config,
  fleet,
  kinds,
  lib,
  mkKind,
  pkgs,
  site,
  ...
}:
let
  hostKey = host: "ssh-host-key-${host}";
  certificate =
    host:
    let
      principals = map (domain: "${host}.${domain}") site.sshd.domains;
    in
    mkKind {
      scope = "host";
      inputs = {
        ca = config.shared.ssh-ca;
        host = config.shared.${hostKey host};
      };
      validation = principals;
      runtimeInputs = [ pkgs.openssh ];
      script = ''
        cp "$in/host.public-key" host.pub
        ssh-keygen -q -s "$in/ca" -I ${host} -h -n ${lib.concatStringsSep "," principals} host.pub
        mv host-cert.pub "$out/value"
      '';
    };
in
{
  shared = {
    # Hosts can read the public key there to compare it with
    # darwinModules/ssh-ca.pub.
    ssh-ca = kinds.sshKey { publish.public-key = "public"; };
  }
  // lib.mapAttrs' (host: _: lib.nameValuePair (hostKey host) (kinds.sshKey { })) fleet.nixos;

  hosts = lib.mapAttrs (host: _: {
    files.ssh-host-cert = certificate host;
    install = {
      "/etc/ssh/ssh_host_ed25519_key".secret = config.shared.${hostKey host};
      "/etc/ssh/ssh_host_ed25519_key.pub" = {
        secret = config.shared.${hostKey host};
        output = "public-key";
        mode = "0444";
      };
    };
  }) fleet.nixos;
}

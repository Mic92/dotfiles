# What the secret bunker holds for the machines of this repo.
# `ship secrets apply` brings the bunker in line with it.
{
  lib,
  fleet,
  mkKind,
  pkgs,
  ...
}:
{
  imports = [
    ./authelia.nix
    ./borgbackup.nix
    ./iroh-ssh.nix
    ./lldap.nix
    ./logs.nix
    ./radicle.nix
    ./retiolum.nix
    ./sshd.nix
    ./tor.nix
    ./users.nix
    ./wireguard.nix
    ./workstation.nix
    ../machines/falks-laptop/secrets.nix
    ../machines/blob64/secrets.nix
    ../machines/eve/certificates.nix
    ../machines/eve/secrets.nix
    ../machines/eva/secrets.nix
    ../machines/matchbox/secrets.nix
  ];

  # Public values that every host may read. Some are also committed in
  # this repository, see services.bunker-creds.pinned.
  groups.public.grants = lib.mapAttrs (_: _: "r") fleet.nixos;

  kinds = {
    # A client secret and its digest, which authelia is given instead of
    # the secret.
    oidcClient =
      args:
      mkKind (
        {
          outputs = [
            "value"
            "hash"
          ];
          runtimeInputs = [
            pkgs.openssl
            pkgs.authelia
            pkgs.gnused
          ];
          script = ''
            openssl rand -hex 32 | tr -d '\n' > "$out/value"
            authelia crypto hash generate pbkdf2 --variant sha512 --password "$(cat "$out/value")" \
              | sed 's/^Digest: //' | tr -d '\n' > "$out/hash"
          '';
        }
        // args
      );
  };
}

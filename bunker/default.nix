# What the secret bunker holds for the machines of this repo.
# `nix run .#bunker-apply` brings the bunker in line with it.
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
    ../machines/bernie/secrets.nix
    ../machines/blob64/secrets.nix
    ../machines/eve/certificates.nix
    ../machines/eve/secrets.nix
    ../machines/eva/secrets.nix
    ../machines/matchbox/secrets.nix
  ];

  _module.args.fleet = import ../machines/fleet.nix;

  # Placeholder until the bunker runs on eve, see machines/eve/modules/bunker.nix.
  bunker.id = lib.mkDefault "0000000000000000000000000000000000000000000000000000000000000000";
  # eve. Without an address, hosts find the bunker by its id through the
  # public iroh relays.
  bunker.addr = lib.mkDefault [ "135.181.61.171:4433" ];

  identities = {
    joerg = {
      serviceAdmin = true;
      idFile = ./ids/joerg;
    };
  }
  # A host creates its key on first start. Its id is then copied from
  # /var/lib/bunker-creds/endpoint-id into ./ids.
  // lib.mapAttrs (host: _: { idFile = ./ids + "/${host}"; }) fleet.hosts;

  # Public values that every host may read. Some are also committed in
  # this repository, see services.bunker-creds.pinned.
  groups.public.grants = lib.mapAttrs (_: _: "r") fleet.hosts;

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

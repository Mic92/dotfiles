# What the secret bunker holds for the machines of this repo.
# `nix run .#bunker-apply` brings the bunker in line with it.
{
  lib,
  mkKind,
  pkgs,
  ...
}:
let
  fleet = import ../machines/fleet.nix;
in
{
  imports = [
    ./borgbackup.nix
    ./lldap.nix
    ../machines/eve/secrets.nix
    ../machines/eva/secrets.nix
  ];

  # Placeholder until the bunker runs on eve.
  bunker.id = lib.mkDefault "0000000000000000000000000000000000000000000000000000000000000000";

  identities = {
    joerg = {
      serviceAdmin = true;
      idFile = ./ids/joerg;
    };
  }
  # A host creates its key on first start. Its id is then copied from
  # /var/lib/bunker-creds/endpoint-id into ./ids.
  // lib.mapAttrs (host: _: { idFile = ./ids + "/${host}"; }) fleet.hosts;
}

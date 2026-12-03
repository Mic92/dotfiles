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
    ./borgbackup.nix
    ./lldap.nix
    ./sshd.nix
    ./wireguard.nix
    ../machines/eve/secrets.nix
    ../machines/eva/secrets.nix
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
}

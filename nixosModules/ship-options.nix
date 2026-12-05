# What the ship command reads from the configuration of a host, see
# pkgs/ship. NixOS and nix-darwin hosts share it.
{ lib, ... }:
{
  options.ship.installFiles = lib.mkOption {
    description = ''
      Secrets that have to be on the disk of the host, because they are
      needed before the secret bunker can be asked. `ship install` and
      `ship secrets push` copy them from the bunker to the path that names them.
    '';
    default = { };
    type = lib.types.attrsOf (
      lib.types.submodule {
        options = {
          group = lib.mkOption { type = lib.types.str; };
          name = lib.mkOption { type = lib.types.str; };
          mode = lib.mkOption {
            type = lib.types.str;
            default = "0400";
          };
          unpack = lib.mkOption {
            type = lib.types.bool;
            default = false;
            description = "The secret is a tar archive that is unpacked in the path.";
          };
        };
      }
    );
  };

  options.ship.publicFiles = lib.mkOption {
    description = ''
      Files of this repository that hold a public value of the bunker,
      because it is needed when the configuration is evaluated. They are
      named by the credential, as in `services.bunker-creds.pinned`.
      `ship secrets apply --write-public` writes them, and the host
      refuses a switch when one differs from the bunker.
    '';
    default = { };
    type = lib.types.attrsOf lib.types.path;
  };
}

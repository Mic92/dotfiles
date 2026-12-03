# Laptops and desktops, see nixosModules/workstation.nix.
{
  config,
  fleet,
  kinds,
  lib,
  mkKind,
  pkgs,
  ...
}:
let
  inherit (config.groups.user-joerg) secrets;
in
{
  groups.user-joerg.secrets = {
    # The login password, stored by hand.
    password = kinds.external { };
    hash = mkKind {
      inputs = { inherit (secrets) password; };
      runtimeInputs = [ pkgs.mkpasswd ];
      script = ''
        mkpasswd -s -m sha-512 < "$in/password" | tr -d '\n' > "$out/value"
      '';
    };
  };

  hosts = lib.genAttrs (fleet.withTag "workstation") (_: {
    consumers = {
      bunker-file-joerg-password-hash."hash@user-joerg" = secrets.hash;
      # Secure boot keys, see nixosModules/limine.nix. A regenerated key
      # has to be enrolled in the firmware again.
      sbctl-keys.keys = mkKind {
        scope = "host";
        outputs = [ "value" ];
        runtimeInputs = [
          pkgs.sbctl
          pkgs.gnutar
        ];
        script = ''
          printf 'keydir: %s/keys\nguid: %s/GUID\n' "$PWD" "$PWD" > sbctl.conf
          sbctl --config sbctl.conf --disable-landlock create-keys
          tar -cf "$out/value" keys
        '';
      };
    };
  });
}

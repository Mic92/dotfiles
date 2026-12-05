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
  shannan = [
    "bernie"
    "jacquardmachine"
  ];
in
{
  # Stored by hand: the password hash of shannan and the ssh key for the
  # build machines of TUM.
  groups.user-shannan.secrets.password-hash = kinds.external { };
  groups.remote-builder.secrets.ssh-key = kinds.external { };
  # The user name and the password for the VPN of the university, one
  # line each.
  groups.tum-vpn.secrets.auth = kinds.external { };

  hosts = lib.mkMerge [
    (lib.genAttrs (fleet.withTag "workstation") (_: {
      consumers = {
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
    }))
    (lib.genAttrs shannan (_: {
      consumers.bunker-file-shannan-password-hash."password-hash@user-shannan" =
        config.groups.user-shannan.secrets.password-hash;
    }))
    (lib.genAttrs (fleet.withTag "remote-builder") (_: {
      consumers.bunker-file-ssh-remote-builder."ssh-key@remote-builder" =
        config.groups.remote-builder.secrets.ssh-key;
    }))
    (lib.genAttrs [ "evo" "turingmachine" ] (_: {
      consumers.bunker-file-tum-vpn-auth."auth@tum-vpn" = config.groups.tum-vpn.secrets.auth;
    }))
    {
      evo.consumers.bunker-file-ssh-remote-builder."ssh-key@remote-builder" =
        config.groups.remote-builder.secrets.ssh-key;
    }
    (lib.genAttrs (fleet.withTag "ip-update") (_: {
      # The TSIG key with which the host updates its address in the zone,
      # in the format of `nsupdate -k`. It is stored by hand, and
      # machines/eve/modules/knot has the same key.
      consumers.ip-update.key = kinds.external { scope = "host"; };
    }))
    {
      dorits-laptop.consumers.bunker-file-dorit-password-hash.value = kinds.external { scope = "host"; };
    }
  ];
}

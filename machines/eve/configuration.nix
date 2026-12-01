# Edit this configuration file to define what should be installed on
# your system.  Help is available in the configuration.nix(5) man page
# and in the NixOS manual (accessible by running ‘nixos-help’).
{
  lib,
  self,
  ...
}:
{
  networking.hostName = "eve";
  networking.hostId = "8425e349";

  # Disable envfs to fix systemd refusing to run with unpopulated /usr/
  services.envfs.enable = lib.mkForce false;

  time.timeZone = "UTC";

  srvos.boot.consoles = lib.mkDefault [ ];

  # Uncapped, the ARC sweeps through all of RAM and leaves unmovable kernel
  # pages behind, until no contiguous megabyte is left for other subsystems.
  boot.kernelParams = [ "zfs.zfs_arc_max=${toString (32 * 1024 * 1024 * 1024)}" ];

  # zram is the only swap device here; zswap in front of it just keeps the
  # compressed pages in a second, less efficient pool.
  disabledModules = [ ../../nixosModules/zswap.nix ];

  imports = [
    self.nixosModules.default
    self.inputs.srvos.nixosModules.server
    self.inputs.srvos.nixosModules.mixins-nginx
    self.inputs.srvos.nixosModules.hardware-hetzner-online-amd
    self.inputs.flakelet-nginx.nixosModules.provider
    self.inputs.flakelet-postgres.nixosModules.provider
    self.inputs.disko.nixosModules.disko

    self.inputs.nix-index-database.nixosModules.nix-index
    { programs.nix-index-database.comma.enable = true; }

    ./modules/atuin.nix
    ./modules/kartei-enroll
    ./modules/authelia.nix
    ./modules/flakelet-relay.nix
    ./modules/vaultwarden.nix
    ./modules/nixbot.nix
    ./modules/synapse.nix
    ./modules/disko.nix
    ./modules/herdr-eternal.nix
    ./modules/gitea
    ./modules/gitea-mq.nix
    ./modules/radicle-mirror.nix
    ./modules/goatcounter.nix
    ./modules/punchcard.nix
    ./modules/grafana.nix
    ./modules/harmonia.nix
    ./modules/lldap.nix
    ./modules/mtls-cache.nix
    ./modules/nix-grpc-store.nix
    ./modules/knot
    ./modules/mastodon-hnbot.nix
    ./modules/network.nix
    ./modules/nextcloud.nix
    ./modules/nginx/default.nix
    ./modules/hermes
    ./modules/litellm.nix
    #./modules/nixos-wiki
    ./modules/packages.nix
    ./modules/paperless.nix
    ./modules/tribuchet.nix
    ./modules/radicle.nix
    ./modules/postgresql.nix
    ./modules/remote-builder.nix
    ./modules/rustdesk-server.nix
    ./modules/shiori
    ./modules/stalwart
    ./modules/stalwart/bulwark.nix
    ./modules/sshd.nix
    ./modules/storagebox.nix
    ./modules/step-ca/default.nix
    ./modules/syncthing.nix
    ./modules/tangled.nix
    ./modules/teamspeak.nix
    ./modules/telegraf.nix
    ./modules/freshrss
    ./modules/unbound.nix
    ./modules/users.nix
    ./modules/wireguard.nix
    ./modules/phantun.nix

    ../../nixosModules/borgbackup.nix
    ../../nixosModules/builder.nix
    ../../nixosModules/docker-zfs.nix
    ../../nixosModules/iperf.nix
    ../../nixosModules/fluent-bit.nix
    ../../nixosModules/rqbit
    ../../nixosModules/samba-dl.nix
    ../../nixosModules/tracing.nix
    ../../nixosModules/uptermd.nix
    ../../nixosModules/zsh.nix
  ];
  nixpkgs.pkgs = self.inputs.nixpkgs.legacyPackages.x86_64-linux;

  # The NixOS release to be compatible with for stateful data such as databases.
}

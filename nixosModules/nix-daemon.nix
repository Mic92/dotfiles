{
  lib,
  config,
  pkgs,
  self,
  ...
}:
{
  imports = [
    ./builder.nix
    self.inputs.harmonia.nixosModules.harmonia
    self.inputs.nix-tarmac.nixosModules.default
  ];

  services.harmonia-dev.gc = {
    enable = true;
    automatic = true;
    dates = "03:15";
    deleteOlderThan = "10d";
    keepRecent = "1d";
  };

  # `ship update` evaluates with it, here and on the machine that builds
  # a system from the flake.
  environment.systemPackages = [
    self.inputs.iets.packages.${pkgs.stdenv.hostPlatform.system}.default
  ];

  # this extends srvos's common settings
  nix = {
    package = self.inputs.nix.packages.${pkgs.stdenv.hostPlatform.system}.nix;

    # set legacy nixpkgs path to flake reference
    nixPath = [ "nixpkgs=flake:nixpkgs" ];

    buildLogRetention = "30d";

    settings = {
      # for nix-direnv
      keep-outputs = true;
      keep-derivations = true;

      # in zfs we trust
      fsync-metadata = config.boot.isContainer || (config.fileSystems."/".fsType or "") != "zfs";
      substituters = [
        "https://hetzner-cache.numtide.com"
      ]
      ++ lib.optional (config.networking.hostName != "eve") "https://cache.thalheim.io";
      trusted-substituters =
        [ ] ++ lib.optional (config.networking.hostName != "eve") "https://cache.thalheim.io";
      trusted-public-keys = [
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
        "cache.thalheim.io-1:R7msbosLEZKrxk/lKxf9BTjOOH7Ax3H0Qj0/6wiHOgc="
      ];

      trusted-users = [
        "@wheel"
        "root"
      ];

      fallback = true;
      warn-dirty = false;
    };
  };

  systemd.timers.nix-cleanup-gcroots = {
    timerConfig = {
      OnCalendar = [ "weekly" ];
      Persistent = true;
    };
    wantedBy = [ "timers.target" ];
  };
  systemd.services.nix-cleanup-gcroots = {
    serviceConfig = {
      Type = "oneshot";
      ExecStart = [
        # delete automatic gcroots older than 30 days
        "${pkgs.findutils}/bin/find /nix/var/nix/gcroots/auto /nix/var/nix/gcroots/per-user -type l -mtime +30 -delete"
        # created by nix-collect-garbage, might be stale
        "${pkgs.findutils}/bin/find /nix/var/nix/temproots -type f -mtime +10 -delete"
        # delete broken symlinks
        "${pkgs.findutils}/bin/find /nix/var/nix/gcroots -xtype l -delete"
      ];
    };
  };

  programs.command-not-found.enable = false;
}

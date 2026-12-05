# Edit this configuration file to define what should be installed on
# your system.  Help is available in the configuration.nix(5) man page
# and in the NixOS manual (accessible by running 'nixos-help').
{
  config,
  pkgs,
  self,
  ...
}:
{
  imports = [
    ../../nixosModules/kde
    ../../nixosModules/packages.nix
    ../../nixosModules/powertop.nix
    ../../nixosModules/fluent-bit.nix
    ../../nixosModules/users.nix
    ../../nixosModules/tracing.nix
    ../../nixosModules/pipewire.nix
    ../../nixosModules/fhs-compat.nix
    ../../nixosModules/rustdesk-client.nix
    ./disko.nix

    self.nixosModules.default
    self.inputs.nixos-hardware.nixosModules.framework-13th-gen-intel
    self.inputs.home-manager.nixosModules.home-manager
    self.inputs.srvos.nixosModules.desktop
  ];

  nixpkgs.pkgs = self.inputs.nixpkgs.legacyPackages.x86_64-linux;

  boot.plymouth.enable = true;
  services.fwupd.enable = true;

  # The hash is stored by hand in the secret bunker. It is kept on disk,
  # because users are created at boot before the bunker can be asked.
  services.bunker-creds.files.dorit-password-hash.path = "/var/lib/bunker-files/dorit-password-hash";
  ship.installFiles."/var/lib/bunker-files/dorit-password-hash" = {
    group = "host-dorits-laptop";
    name = "bunker-file-dorit-password-hash.service/value";
  };
  users.users.dorit.hashedPasswordFile = config.services.bunker-creds.files.dorit-password-hash.path;

  clan.core.deployment.requireExplicitUpdate = true;

  i18n.defaultLocale = "de_DE.UTF-8";

  users.users.dorit = {
    isNormalUser = true;
    home = "/home/dorit";
    extraGroups = [
      "wheel"
      "plugdev"
      "adbusers"
      "input"
      "kvm"
      "networkmanager"
    ];
    shell = "/run/current-system/sw/bin/zsh";
    uid = 1001;
    inherit (config.users.users.joerg) openssh;
  };

  networking.hostName = "dorits-laptop";
  networking.retiolum.nodename = "doritslaptop";

  networking.networkmanager.enable = true;
  time.timeZone = null;
  services.geoclue2.enable = true;

  hardware = {
    graphics.enable = true;
    graphics.enable32Bit = true;
    bluetooth.enable = true;
  };

  environment.systemPackages = with pkgs; [
    firefox
    celluloid
    mpv
    inkscape
    ubuntu-classic
    aspell
    aspellDicts.de
    aspellDicts.fr
    aspellDicts.en
    hunspell
    hunspellDicts.en-gb-ise
    gimp
    wl-clipboard
    poppler-utils
    libreoffice
    self.packages.${pkgs.stdenv.hostPlatform.system}.cewe-fotowelt
  ];

  services.rustdesk-client.users = [ "dorit" ];
  fonts.enableDefaultPackages = true;

  documentation.doc.enable = false;
  documentation.man.enable = false;

  services.openssh.enable = true;
  services.printing = {
    enable = true;
    browsing = true;
    drivers = [ pkgs.gutenprint ];
  };
  system.stateVersion = "24.11";
}

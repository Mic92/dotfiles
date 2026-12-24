{
  config,
  pkgs,
  self,
  ...
}:
{
  imports = [
    ../../nixosModules/parents-laptop.nix
    ./disko.nix
    self.inputs.nixos-hardware.nixosModules.framework-13th-gen-intel
  ];

  networking.hostName = "dorits-laptop";
  networking.retiolum.nodename = "doritslaptop";

  # The hash is stored by hand in the secret bunker. It is kept on disk,
  # because users are created at boot before the bunker can be asked.
  services.bunker-creds.files.dorit-password-hash.path = "/var/lib/bunker-files/dorit-password-hash";
  ship.installFiles."/var/lib/bunker-files/dorit-password-hash" = {
    group = "host-dorits-laptop";
    name = "bunker-file-dorit-password-hash.service/value";
  };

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
    hashedPasswordFile = config.services.bunker-creds.files.dorit-password-hash.path;
    inherit (config.users.users.joerg) openssh;
  };
  services.rustdesk-client.users = [ "dorit" ];
  services.matchbox-share.users = [ "dorit" ];

  environment.systemPackages = [ self.packages.${pkgs.stdenv.hostPlatform.system}.cewe-fotowelt ];

  system.stateVersion = "24.11";
}

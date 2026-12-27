{ config, ... }:
{
  # The hash is stored by hand in the secret bunker, see bunker/workstation.nix.
  users.users.shannan = {
    isNormalUser = true;
    home = "/home/shannan";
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
    hashedPasswordFile = config.services.bunker-creds.files.shannan-password-hash.path;
    inherit (config.users.users.joerg) openssh;
  };
}

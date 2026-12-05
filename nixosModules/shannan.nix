{ config, ... }:
{
  # The hash is stored by hand in the secret bunker. It is kept on disk,
  # because users are created at boot before the bunker can be asked.
  services.bunker-creds.files.shannan-password-hash = {
    credentials = [ "password-hash@user-shannan" ];
    path = "/var/lib/bunker-files/shannan-password-hash";
  };

  ship.installFiles.${config.services.bunker-creds.files.shannan-password-hash.path} = {
    group = "user-shannan";
    name = "password-hash";
  };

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

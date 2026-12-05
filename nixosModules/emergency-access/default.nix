# A password for the emergency shell of the initrd, to debug a boot that
# fails. The password is in the secret bunker, see bunker/users.nix.
{ config, lib, ... }:
let
  hash = ./. + "/${config.networking.hostName}.hash";
in
{
  boot.initrd.systemd.emergencyAccess = lib.fileContents hash;
}

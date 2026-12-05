# A password for the emergency shell of the initrd, to debug a boot that
# fails. The password is in the secret bunker, see bunker/users.nix.
{ config, lib, ... }:
let
  hash = ./. + "/${config.networking.hostName}.hash";
in
{
  # `ship secrets apply --write-public` writes the file for a new host,
  # see ship.publicFiles in ../root-password.nix.
  boot.initrd.systemd.emergencyAccess = lib.mkIf (builtins.pathExists hash) (lib.fileContents hash);
}

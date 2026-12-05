# The secret bunker for the machines of this repo.
#
# `ship init` makes the bunker on the machine of the admin, and
# `ship secrets push eve` brings it here, see pkgs/ship.
{ lib, self, ... }:
let
  admin = ../../../bunker/ids/joerg;
  backup = ../../../bunker/backup.pub;
in
{
  imports = [ self.inputs.secret-bunker-iroh.nixosModules.bunker ];

  services.bunker = {
    enable = true;
    port = 4433;
    openFirewall = true;
    # The database is created once both files exist: the id of the first
    # admin, and the age recipient of the offline recovery key.
    init = lib.mkIf (builtins.pathExists admin && builtins.pathExists backup) {
      adminId = lib.trim (builtins.readFile admin);
      adminName = "joerg";
      backupPubkey = lib.trim (builtins.readFile backup);
    };
  };
}

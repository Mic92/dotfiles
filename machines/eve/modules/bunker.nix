# The secret bunker for the machines of this repo.
#
# The endpoint key is generated on first start. The service logs its id
# as "bunker endpoint id", and that id goes into bunker/default.nix as
# `bunker.id`.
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

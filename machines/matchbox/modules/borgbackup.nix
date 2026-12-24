{ lib, ... }:
{
  options.services.borgbackup.jobs = lib.mkOption {
    type = lib.types.attrsOf (
      lib.types.submodule {
        config.exclude = [ "/mnt/hdd/public/falk/Hoerbuch" ];
      }
    );
  };

  config.backup.folders = [ "/mnt/hdd" ];
}

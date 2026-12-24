{ pkgs, ... }:
{
  fileSystems."/mnt/backup" = {
    device = "/dev/disk/by-id/ata-WDC_WD20EARX-00PASB0_WD-WCAZAD901596";
    fsType = "ext4";
    autoFormat = true;
    options = [
      "noauto,x-systemd.idle-timeout=60,x-systemd.device-timeout=10s,x-systemd.mount-timeout=10s"
    ];
  };

  systemd.tmpfiles.rules = [ "d /mnt/backup 0755 root root -" ];

  services.rsnapshot = {
    enable = true;
    enableManualRsnapshot = true;
    extraConfig = ''
      snapshot_root	/mnt/backup/rsnapshot
      cmd_preexec	${pkgs.writeShellScript "mount" ''
        set -eux -o pipefail
        if ! ${pkgs.util-linux}/bin/mountpoint -q /mnt/backup; then
          ${pkgs.util-linux}/bin/mount /mnt/backup
        fi
      ''}
      cmd_postexec	${pkgs.writeShellScript "umount" ''
        set -eux -o pipefail
        cat > /var/log/telegraf/borgbackup-matchbox.service <<EOF
        task,frequency=weekly last_run=$(date +%s)i,state="ok"
        EOF
        ${pkgs.util-linux}/bin/umount /mnt/backup
      ''}
      retain	daily	30
      retain	monthly	3
      exclude	/mnt/hdd/public/falk/Hoerbuch
      backup	/home	matchbox/
      backup	/etc	matchbox/
      backup	/var	matchbox/
      backup	/root	matchbox/
      backup	/mnt/hdd/public/Dorit	matchbox/
      backup	/mnt/hdd/public/falk	matchbox/
      backup	/mnt/hdd/public/Daniela	matchbox/
      backup	/mnt/hdd/public/Bilder	matchbox/
      backup	/mnt/hdd/public/Joerg	matchbox/
    '';
    cronIntervals = {
      monthly = "0 2 1 * *";
      daily = "0 5 * * *";
    };
  };
}

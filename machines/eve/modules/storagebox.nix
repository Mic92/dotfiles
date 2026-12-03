{ config, pkgs, ... }:
{
  clan.core.vars.generators.storagebox-smb = {
    files.credentials = { };
    prompts.password.description = "Hetzner storage box u664466-sub1 SMB password";
    script = ''
      printf 'username=u664466-sub1\npassword=%s\n' "$(cat "$prompts/password")" > "$out/credentials"
    '';
  };

  clan.core.vars.generators.storagebox-torrent = {
    files.credentials = { };
    prompts.password.description = "Hetzner storage box u664466-sub3 SMB password";
    script = ''
      printf 'username=u664466-sub3\npassword=%s\n' "$(cat "$prompts/password")" > "$out/credentials"
    '';
  };

  services.borgbackup.jobs.storagebox.repo = "ssh://u664466-sub2@u664466.your-storagebox.de:23/./eve";

  environment.systemPackages = [ pkgs.cifs-utils ];

  fileSystems."/mnt/storagebox" = {
    device = "//u664466-sub1.your-storagebox.de/u664466-sub1";
    fsType = "cifs";
    options = [
      "credentials=${config.clan.core.vars.generators.storagebox-smb.files.credentials.path}"
      "seal"
      "vers=3.1.1"
      "uid=0"
      "gid=0"
      "file_mode=0660"
      "dir_mode=0770"
      "_netdev"
      "nofail"
      "x-systemd.automount"
      "x-systemd.idle-timeout=10min"
      "x-systemd.mount-timeout=30s"
    ];
  };

  # Separate sub-account, so the torrent client cannot reach the backups.
  # Soft mount (the default): a hanging storage box must not block the nginx
  # workers that serve the downloads.
  fileSystems."/var/lib/rqbit/downloads" = {
    device = "//u664466-sub3.your-storagebox.de/u664466-sub3";
    fsType = "cifs";
    options = [
      "credentials=${config.clan.core.vars.generators.storagebox-torrent.files.credentials.path}"
      "seal"
      "vers=3.1.1"
      # With seal the default 4M I/O size needs multi-megabyte contiguous
      # buffers for encryption; on fragmented memory these allocations fail
      # and writes crawl.
      "rsize=65536"
      "wsize=65536"
      "uid=rqbit"
      "gid=rqbit"
      "file_mode=0640"
      "dir_mode=0750"
      "_netdev"
      "nofail"
      "x-systemd.mount-timeout=30s"
    ];
  };

  # Without the mount rqbit would see an empty directory and download
  # everything again onto the local disk.
  systemd.services.rqbit.unitConfig.RequiresMountsFor = [ "/var/lib/rqbit/downloads" ];
}

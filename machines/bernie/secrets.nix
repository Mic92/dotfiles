{ kinds, ... }:
{
  # The password of the samba user shannan.
  hosts.bernie.consumers.samba-smbd.password = kinds.passphrase {
    words = 5;
    scope = "host";
  };
}

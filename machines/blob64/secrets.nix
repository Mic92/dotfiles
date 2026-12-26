{ config, kinds, ... }:
{
  # The password of the admin of photoprism, stored by hand.
  groups.photoprism.secrets.PHOTOPRISM_ADMIN_PASSWORD_FILE = kinds.external { };
  # The <ca>, <cert>, <key> and <tls-crypt> blocks of a profile from
  # https://airvpn.org/generator/, stored by hand.
  groups.openvpn-airvpn.secrets.keys = kinds.external { };

  hosts.blob64.consumers = {
    photoprism = config.groups.photoprism.secrets;
    openvpn-airvpn = config.groups.openvpn-airvpn.secrets;
  };
}

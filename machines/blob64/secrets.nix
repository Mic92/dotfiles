{ kinds, ... }:
{
  # The password of the admin of photoprism, stored by hand.
  hosts.blob64.consumers.photoprism.PHOTOPRISM_ADMIN_PASSWORD_FILE = kinds.external { };
  # The <ca>, <cert>, <key> and <tls-crypt> blocks of a profile from
  # https://airvpn.org/generator/, stored by hand.
  hosts.blob64.consumers.openvpn-airvpn.keys = kinds.external { };
}

{ kinds, ... }:
{
  # The password of the admin of photoprism, stored by hand.
  hosts.blob64.consumers.photoprism.PHOTOPRISM_ADMIN_PASSWORD_FILE = kinds.external { };
}

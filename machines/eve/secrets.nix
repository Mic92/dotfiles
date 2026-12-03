{ kinds, config, ... }:
let
  eve = config.hosts.eve.consumers;
  ldapPassword = kinds.random {
    bytes = 24;
    format = "base64";
  };
in
{
  hosts.eve.consumers = {
    paperless-scheduler.PAPERLESS_ADMIN_PASSWORD = kinds.passphrase { words = 3; };

    grafana.secret-key = kinds.random { };
    grafana.lldap-bind-password = ldapPassword;

    # lldap-ensure sets the password of every user it creates.
    lldap-ensure.grafana-password = eve.grafana.lldap-bind-password;
    lldap-ensure.goatcounter-password = ldapPassword;

    bunker-file-goatcounter-env.value = kinds.envFile {
      SMTP_PASSWORD = eve.lldap-ensure.goatcounter-password;
    };
  };
}

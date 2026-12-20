{
  kinds,
  config,
  lib,
  mkKind,
  pkgs,
  ...
}:
let
  eve = config.hosts.eve.consumers;
  inherit (config) groups;
  ldapPassword = kinds.random {
    bytes = 24;
    format = "base64";
  };

  # An account in lldap. lldap-ensure sets its password, and the service
  # reads the password as `variable` from an env file.
  account =
    {
      name,
      variable ? "SMTP_PASSWORD",
      file ? "${name}-env",
      host ? "eve",
    }:
    {
      groups.${name}.secrets = {
        password = ldapPassword;
        env = kinds.envFile { ${variable} = groups.${name}.secrets.password; };
      };
      hosts = lib.mkMerge [
        { eve.consumers.lldap-ensure."password@${name}" = groups.${name}.secrets.password; }
        { ${host}.consumers."bunker-file-${file}"."env@${name}" = groups.${name}.secrets.env; }
      ];
    };

  # A secret in the group `group` that is written to a file of its own.
  file = group: name: {
    "bunker-file-${group}-${name}"."${name}@${group}" = groups.${group}.secrets.${name};
  };
in
{
  imports = map account [
    { name = "goatcounter"; }
    {
      name = "alertmanager";
      host = "eva";
    }
    {
      name = "lldap-smtp";
      variable = "LLDAP_SMTP_OPTIONS__PASSWORD";
    }
    {
      name = "vaultwarden-smtp";
      file = "vaultwarden-env";
    }
  ];

  hosts.eve.consumers = lib.mkMerge [
    {
      paperless-scheduler.PAPERLESS_ADMIN_PASSWORD = kinds.passphrase { words = 5; };

      grafana.secret-key = kinds.random { };
      grafana.lldap-bind-password = ldapPassword;
      grafana."password@loki" = groups.loki.secrets.password;

      missioncontrol.caldav-password = ldapPassword;
      # The assistant in the kitchen: a Kagi session link to search the
      # web with and a Google Maps API key for routes.
      missioncontrol.search-session = kinds.external { };
      missioncontrol.maps-key = kinds.external { };

      # lldap-ensure sets the password of every user it creates.
      lldap-ensure = {
        "caldav-password@missioncontrol" = eve.missioncontrol.caldav-password;
        "lldap-bind-password@grafana" = eve.grafana.lldap-bind-password;
        "ldap-bind-password@authelia-main" = eve.authelia-main.ldap-bind-password;
        "ldap-password@vaultwarden_ldap" = eve.vaultwarden_ldap.ldap-password;
        "ldap-password@hermes" = groups.hermes.secrets.ldap-password;
      };

      authelia-main = {
        oidcHmacSecretFile = kinds.random {
          bytes = 64;
          format = "base64";
          scope = "host";
        };
        oidcIssuerPrivateKeyFile = kinds.rsaKey { scope = "host"; };
        "oidc-client-secret.hash@nixbot" = eve.nixbot.oidc-client-secret;
        "oidc-client-secret.hash@matrix-synapse" = eve.matrix-synapse.oidc-client-secret;
        "oidc-client-secret.hash@punchcard" = groups.punchcard.secrets.oidc-client-secret;
      };
      nixbot = {
        oidc-client-secret = kinds.oidcClient { };
        # Stored by hand: a Gitea access token (write:repository,
        # write:issue, read:user), the Gitea OAuth client secret, and the
        # Codecov upload token for harmonia.
        gitea-token = kinds.external { };
        gitea-oauth-secret = kinds.external { };
        codecov-token = kinds.external { };
        tangled-api-token = kinds.random { };
        tangled-webhook-secret = kinds.random { };
        # The credential names are the ones nixbot looks up for a repository.
        "effects-secret__github_colon_nix-community_slash_harmonia" = mkKind {
          inputs.token = eve.nixbot.codecov-token;
          runtimeInputs = [ pkgs.jq ];
          script = ''
            jq -n --rawfile token "$in/token" '{ codecov: { data: { token: $token } } }' > "$out/value"
          '';
        };
        # Signing keys of the F-Droid repository of tincr. The fingerprint
        # of the repository key is public.
        "effects-secret__github_colon_tincr_slash_tincr" = mkKind {
          outputs = [
            "value"
            "fingerprint"
          ];
          runtimeInputs = [
            pkgs.jdk17_headless
            pkgs.jq
            pkgs.openssl
          ];
          script = ''
            pw=$(openssl rand -hex 16)
            for k in apk repo; do
              keytool -genkeypair -keystore $k.p12 -storetype PKCS12 -alias $k \
                -keyalg RSA -keysize 4096 -validity 10000 -dname CN=tincr \
                -storepass "$pw" -keypass "$pw"
            done
            keytool -exportcert -keystore repo.p12 -alias repo -storepass "$pw" |
              openssl dgst -sha256 -hex | cut -d" " -f2 | tr a-f A-F > "$out/fingerprint"
            jq -n --arg a "$(base64 -w0 apk.p12)" --arg r "$(base64 -w0 repo.p12)" --arg p "$pw" \
              '{ fdroid: { data: { apk_keystore: $a, repo_keystore: $r, password: $p } } }' > "$out/value"
          '';
        };
      };
      bunker-file-tack-env."tack-env@nixbot" = groups.nixbot.secrets.tack-env;
      matrix-synapse.oidc-client-secret = kinds.oidcClient { };
      bunker-file-punchcard-env."env@punchcard" = groups.punchcard.secrets.env;

      vaultwarden_ldap = {
        ldap-password = ldapPassword;
        # The second output is the line ADMIN_TOKEN='<argon2 hash>'.
        admin-token = mkKind {
          outputs = [
            "value"
            "env"
          ];
          runtimeInputs = [
            pkgs.openssl
            pkgs.libargon2
          ];
          script = ''
            openssl rand 64 | openssl base64 -A | tr '+/' '-_' | tr -d '=' > "$out/value"
            salt=$(openssl rand -base64 16 | tr -d '\n')
            # The preset of bitwarden: m=64MiB, t=3, p=4.
            hash=$(printf %s "$(cat "$out/value")" | argon2 "$salt" -id -t 3 -m 16 -p 4 -l 32 -e)
            echo "ADMIN_TOKEN='$hash'" > "$out/env"
          '';
        };
      };
      bunker-file-vaultwarden-env."admin-token.env@vaultwarden_ldap" = eve.vaultwarden_ldap.admin-token;

      bunker-file-litellm-env."env@litellm" = groups.litellm.secrets.env;
      bunker-file-litellm-nginx-auth."master-key@litellm" = groups.litellm.secrets.master-key;
    }
    # The hermes container gets each of its credentials as a file.
    (file "hermes" "slack-bot-token")
    (file "hermes" "slack-app-token")
    (file "hermes" "anthropic-api-key")
    (file "hermes" "ldap-password")
    (file "litellm" "master-key")
    (file "shiori" "env")
    (file "storagebox" "smb-credentials")
    (file "storagebox" "torrent-credentials")
    (file "livekit" "keys")
    (file "kartei-enroll" "private-key")
    (file "bulwark" "session-secret")
    (file "bluesky-pds" "env")
    {
      bunker-file-rustdesk-key."key@rustdesk" = groups.rustdesk.secrets.key;
      bunker-file-rustdesk-pub."key.public-key@rustdesk" = groups.rustdesk.secrets.key;
    }
    (file "tangled-knot" "env")
    {
      gitea-mq = {
        # The private keys (PEM) of the GitHub Apps are stored by hand.
        github-private-key = kinds.external { };
        github-webhook-secret = kinds.passphrase { words = 6; };
      };
      radicle-mirror = {
        gh-app-key = kinds.external { };
        webhook-secret = kinds.passphrase { words = 6; };
        radicle-key = kinds.sshKey { };
      };
    }
    {
      # Accounts in lldap. gitea also sends mail with its password.
      gitea.mail-password = ldapPassword;
      nextcloud-ldap-config.ldap-password = ldapPassword;
      matrix-synapse.ldap-bind-password = ldapPassword;
      lldap-ensure = {
        "ldap-bind-password@matrix-synapse" = eve.matrix-synapse.ldap-bind-password;
        "mail-password@gitea" = eve.gitea.mail-password;
        "ldap-password@nextcloud-ldap-config" = eve.nextcloud-ldap-config.ldap-password;
      };

      # Stored by hand:
      #   password of joerg.hackernews50@thalheim.io on toot.matereal.eu
      mastodon-hnbot.password = kinds.external { };
      #   password of the admin of grafana
      grafana.admin-password = kinds.external { };
      #   license key of the MaxMind account that downloads GeoLite2
      geoipupdate.license-key = kinds.external { };
      #   signing key of cache.thalheim.io
      harmonia-dev.sign-key-0 = kinds.external { };
      #   private key (PEM), webhook secret and OAuth client secret of the
      #   GitHub App of nixbot
      nixbot = {
        github-app-secret-key = kinds.external { };
        github-webhook-secret = kinds.external { };
        github-oauth-secret = kinds.external { };
      };
    }
    {
      gomuks.password-hash = mkKind {
        scope = "host";
        inputs.password = groups.gomuks-password.secrets.value;
        runtimeInputs = [ pkgs.mkpasswd ];
        # Go's x/crypto/bcrypt takes the $2b$ prefix; the cost of gomuks' own prompt.
        script = ''
          mkpasswd -m bcrypt -R 12 -s < "$in/password" | tr -d '\n' > "$out/value"
        '';
      };
    }
    (file "knot" "keys")
    (file "acme" "rfc2136-env")
    (file "nginx" "secure-link")
    (file "tum-builder" "ssh-key")
    (file "wg-sicily" "private-key")
    {
      stalwart = groups.stalwart.secrets;
      lldap-ensure."ldap_password@stalwart" = groups.stalwart.secrets.ldap_password;
      # One "alias destination" per line, stored by hand.
      stalwart-aliases.aliases = kinds.external { };
    }
  ];

  # Stored by hand.
  groups = {
    # TSIG keys in the format of knot:
    #   key:
    #   - id: acme
    #     algorithm: hmac-sha256
    #     secret: …
    # A key is made with `keymgr -t <id> hmac-sha256`.
    knot.secrets.keys = kinds.external { };
    # The key `acme` of knot for lego:
    #   RFC2136_NAMESERVER=ns1.thalheim.io
    #   RFC2136_TSIG_ALGORITHM=hmac-sha256.
    #   RFC2136_TSIG_KEY=acme
    #   RFC2136_TSIG_SECRET="…"
    acme.secrets.rfc2136-env = kinds.external { };
    # An nginx snippet with the secure_link_md5 directive of the download sites.
    nginx.secrets.secure-link = kinds.external { };
    # The ssh key for the build machines of TUM.
    tum-builder.secrets.ssh-key = kinds.external { };
    # The peer knows the public key of this WireGuard key.
    wg-sicily.secrets.private-key = kinds.external { };
  };

  groups.nixbot.secrets.tack-env = kinds.envFile {
    TACK_BUILDKITE_TOKEN = eve.nixbot.tangled-api-token;
    TACK_BUILDKITE_WEBHOOK_SECRET = eve.nixbot.tangled-webhook-secret;
  };

  groups.shiori.secrets = {
    http-secret-key = kinds.random { bytes = 16; };
    env = kinds.envFile { SHIORI_HTTP_SECRET_KEY = groups.shiori.secrets.http-secret-key; };
  };

  # The passwords of the Hetzner storage box sub-accounts are stored by hand.
  groups.storagebox.secrets =
    let
      credentials =
        user: password:
        mkKind {
          inputs = { inherit password; };
          script = ''
            printf 'username=%s\npassword=%s\n' ${user} "$(cat "$in/password")" > "$out/value"
          '';
        };
    in
    {
      smb-password = kinds.external { };
      torrent-password = kinds.external { };
      smb-credentials = credentials "u664466-sub1" groups.storagebox.secrets.smb-password;
      torrent-credentials = credentials "u664466-sub3" groups.storagebox.secrets.torrent-password;
    };

  groups.livekit.secrets.keys = mkKind {
    runtimeInputs = [
      pkgs.livekit
      pkgs.gawk
    ];
    script = ''
      livekit-server generate-keys | awk '/API Secret/{print "lk-jwt-service: " $3}' > "$out/value"
    '';
  };

  # The private key (PEM) of the GitHub App krebs/kartei-enroll, stored by hand.
  groups.kartei-enroll.secrets.private-key = kinds.external { };

  groups.bluesky-pds.secrets =
    let
      hex16 = kinds.random { bytes = 16; };
    in
    {
      jwt-secret = hex16;
      admin-password = hex16;
      plc-rotation-key = mkKind {
        runtimeInputs = [
          pkgs.openssl
          pkgs.unixtools.xxd
        ];
        script = ''
          openssl ecparam -name secp256k1 -genkey -noout -outform DER |
            tail -c +8 | head -c 32 | xxd -p -c 32 | tr -d '\n' > "$out/value"
        '';
      };
      env =
        with groups.bluesky-pds.secrets;
        kinds.envFile {
          PDS_JWT_SECRET = jwt-secret;
          PDS_ADMIN_PASSWORD = admin-password;
          PDS_PLC_ROTATION_KEY_K256_PRIVATE_KEY_HEX = plc-rotation-key;
        };
    };

  groups.tangled-knot.secrets = {
    # Losing this key makes the knot's sealed signing key unreadable.
    master-key = kinds.random { format = "base64"; };
    env = kinds.envFile { KNOT_MASTER_KEY = groups.tangled-knot.secrets.master-key; };
  };

  # hbbs wants the secret key of libsodium: base64 of seed and public key.
  groups.rustdesk.secrets.key = mkKind {
    outputs = [
      "value"
      "public-key"
    ];
    runtimeInputs = [ pkgs.openssl ];
    script = ''
      until
        openssl genpkey -algorithm ed25519 -outform DER -out key.der
        openssl pkey -inform DER -in key.der -pubout -outform DER | tail -c 32 > pub
        base64 -w0 pub > "$out/public-key"
        # hbbs avoids these too, the key ends up in file names of its clients
        [[ $(< "$out/public-key") != */* ]]
      do :; done
      { tail -c 32 key.der; cat pub; } | base64 -w0 > "$out/value"
    '';
  };

  # The web password of gomuks. eve only gets its hash.
  groups.gomuks-password.secrets.value = kinds.passphrase { words = 6; };

  groups.bulwark.secrets.session-secret = kinds.random { format = "base64"; };

  # stalwart-provision and stalwart-aliases load credentials of stalwart
  # under the same names.
  hosts.eve.units = {
    stalwart-provision.group = "stalwart";
    stalwart-aliases.group = "stalwart";
  };

  # The names are the credentials of services.stalwart.credentials.
  groups.stalwart.secrets = {
    ldap_password = ldapPassword;
    admin = kinds.random {
      bytes = 24;
      format = "base64";
    };
  }
  // lib.listToAttrs (
    lib.concatMap (
      domain:
      map
        (
          { algo, script }:
          lib.nameValuePair "dkim-${domain}.${algo}" (mkKind {
            # The second output is the TXT record, which is committed in
            # machines/eve/modules/stalwart/dkim.
            outputs = [
              "value"
              "txt"
            ];
            runtimeInputs = [ pkgs.openssl ];
            inherit script;
          })
        )
        [
          {
            algo = "rsa";
            script = ''
              openssl genpkey -algorithm RSA -pkeyopt rsa_keygen_bits:2048 -out "$out/value"
              printf 'v=DKIM1; k=rsa; p=%s' \
                "$(openssl pkey -in "$out/value" -pubout -outform DER | base64 -w0)" > "$out/txt"
            '';
          }
          {
            algo = "ed25519";
            script = ''
              openssl genpkey -algorithm ed25519 -out "$out/value"
              printf 'v=DKIM1; k=ed25519; p=%s' \
                "$(openssl pkey -in "$out/value" -pubout -outform DER | tail -c 32 | base64 -w0)" > "$out/txt"
            '';
          }
        ]
    ) (import ./modules/stalwart/dkim-domains.nix)
  );

  groups.punchcard.secrets = {
    oidc-client-secret = kinds.oidcClient { };
    env = kinds.envFile { OIDC_CLIENT_SECRET = groups.punchcard.secrets.oidc-client-secret; };
  };

  # The three tokens are stored by hand:
  #   slack-bot-token    Slack bot token (xoxb-…) of the Hermes app
  #   slack-app-token    Slack app-level token (xapp-…) with connections:write
  #   anthropic-api-key  Anthropic token
  groups.hermes.secrets = {
    slack-bot-token = kinds.external { };
    slack-app-token = kinds.external { };
    anthropic-api-key = kinds.external { };
    ldap-password = kinds.random { bytes = 32; };
  };

  groups.litellm.secrets = {
    # Stored by hand: the API key for https://inference.p0.contact
    p0-api-key = kinds.external { };
    master-key = mkKind {
      runtimeInputs = [ pkgs.openssl ];
      script = ''
        printf 'sk-%s' "$(openssl rand -hex 32)" > "$out/value"
      '';
    };
    env = kinds.envFile {
      LITELLM_MASTER_KEY = groups.litellm.secrets.master-key;
      P0_API_KEY = groups.litellm.secrets.p0-api-key;
    };
  };
}

{
  kinds,
  config,
  lib,
  mkKind,
  pkgs,
  ...
}:
let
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
        { ${host}.files.${file} = groups.${name}.secrets.env; }
      ];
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

  hosts.eve.files = {
    # The hermes container gets each of its credentials as a file.
    hermes-slack-bot-token = groups.hermes.secrets.slack-bot-token;
    hermes-slack-app-token = groups.hermes.secrets.slack-app-token;
    hermes-anthropic-api-key = groups.hermes.secrets.anthropic-api-key;
    hermes-ldap-password = groups.hermes.secrets.ldap-password;
    litellm-master-key = groups.litellm.secrets.master-key;
    shiori-env = groups.shiori.secrets.env;
    storagebox-smb-credentials = groups.storagebox.secrets.smb-credentials;
    storagebox-torrent-credentials = groups.storagebox.secrets.torrent-credentials;
    livekit-keys = groups.livekit.secrets.keys;
    kartei-enroll-private-key = groups.kartei-enroll.secrets.private-key;
    bulwark-session-secret = groups.bulwark.secrets.session-secret;
    bluesky-pds-env = groups.bluesky-pds.secrets.env;
    tangled-knot-env = groups.tangled-knot.secrets.env;
    knot-keys = groups.knot.secrets.keys;
    acme-rfc2136-env = groups.acme.secrets.rfc2136-env;
    nginx-secure-link = groups.nginx.secrets.secure-link;
    rqbit-env = groups.rqbit.secrets.env;
    tum-builder-ssh-key = groups.tum-builder.secrets.ssh-key;
    wg-sicily-private-key = groups.wg-sicily.secrets.private-key;
    litellm-env = groups.litellm.secrets.env;
    litellm-nginx-auth = groups.litellm.secrets.master-key;
    punchcard-env = groups.punchcard.secrets.env;
    rustdesk-key = groups.rustdesk.secrets.key;
    rustdesk-pub = {
      secret = groups.rustdesk.secrets.key;
      output = "public-key";
    };
    tack-env = groups.nixbot.secrets.tack-env;
  };

  hosts.eve.consumers = lib.mkMerge [
    # Services that load all secrets of the group with their name.
    (lib.genAttrs [
      "geoipupdate"
      "gitea"
      "gitea-mq"
      "grafana"
      "harmonia-dev"
      "mastodon-hnbot"
      "matrix-synapse"
      "missioncontrol"
      "nextcloud-ldap-config"
      "paperless-scheduler"
      "radicle-mirror"
      "vaultwarden_ldap"
    ] (name: groups.${name}.secrets))
    {
      # tack-env is a file, see hosts.eve.files.
      nixbot = removeAttrs groups.nixbot.secrets [ "tack-env" ];

      stalwart = removeAttrs groups.stalwart.secrets [ "aliases" ];
      stalwart-aliases = { inherit (groups.stalwart.secrets) aliases; };

      grafana."password@loki" = groups.loki.secrets.password;

      # lldap-ensure sets the password of every user it creates.
      lldap-ensure = {
        "caldav-password@missioncontrol" = groups.missioncontrol.secrets.caldav-password;
        "lldap-bind-password@grafana" = groups.grafana.secrets.lldap-bind-password;
        "ldap-bind-password@authelia-main" = groups.authelia-main.secrets.ldap-bind-password;
        "ldap-password@vaultwarden_ldap" = groups.vaultwarden_ldap.secrets.ldap-password;
        "ldap-password@hermes" = groups.hermes.secrets.ldap-password;
        "mail-password@gitea" = groups.gitea.secrets.mail-password;
        "ldap-password@nextcloud-ldap-config" = groups.nextcloud-ldap-config.secrets.ldap-password;
        "ldap_password@stalwart" = groups.stalwart.secrets.ldap_password;
      };

      authelia-main = {
        oidcHmacSecretFile = kinds.random {
          bytes = 64;
          format = "base64";
        };
        oidcIssuerPrivateKeyFile = kinds.rsaKey { };
        "oidc-client-secret.hash@nixbot" = groups.nixbot.secrets.oidc-client-secret;
        "oidc-client-secret.hash@matrix-synapse" = groups.matrix-synapse.secrets.oidc-client-secret;
        "oidc-client-secret.hash@punchcard" = groups.punchcard.secrets.oidc-client-secret;
      };

      # The file also has the line of the account `vaultwarden-smtp`.
      bunker-file-vaultwarden-env."admin-token.env@vaultwarden_ldap" =
        groups.vaultwarden_ldap.secrets.admin-token;
    }
  ];

  groups.paperless-scheduler.secrets.PAPERLESS_ADMIN_PASSWORD = kinds.passphrase { words = 5; };

  groups.grafana.secrets = {
    secret-key = kinds.random { };
    lldap-bind-password = ldapPassword;
    # The password of the admin, stored by hand.
    admin-password = kinds.external { };
  };

  groups.missioncontrol.secrets = {
    caldav-password = ldapPassword;
    # The assistant in the kitchen: a Kagi session link to search the
    # web with and a Google Maps API key for routes.
    search-session = kinds.external { };
    maps-key = kinds.external { };
  };

  groups.nixbot.secrets = {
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
      inputs.token = groups.nixbot.secrets.codecov-token;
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
    # The private key (PEM), webhook secret and OAuth client secret of the
    # GitHub App, stored by hand.
    github-app-secret-key = kinds.external { };
    github-webhook-secret = kinds.external { };
    github-oauth-secret = kinds.external { };
    tack-env = kinds.envFile {
      TACK_BUILDKITE_TOKEN = groups.nixbot.secrets.tangled-api-token;
      TACK_BUILDKITE_WEBHOOK_SECRET = groups.nixbot.secrets.tangled-webhook-secret;
    };
  };

  groups.matrix-synapse.secrets.oidc-client-secret = kinds.oidcClient { };

  groups.vaultwarden_ldap.secrets = {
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

  # The private keys (PEM) of the GitHub Apps are stored by hand.
  groups.gitea-mq.secrets = {
    github-private-key = kinds.external { };
    github-webhook-secret = kinds.passphrase { words = 6; };
  };
  groups.radicle-mirror.secrets = {
    gh-app-key = kinds.external { };
    webhook-secret = kinds.passphrase { words = 6; };
    radicle-key = kinds.sshKey { };
  };

  # Accounts in lldap. gitea also sends mail with its password.
  groups.gitea.secrets.mail-password = ldapPassword;
  groups.nextcloud-ldap-config.secrets.ldap-password = ldapPassword;

  # Stored by hand.
  groups = {
    # The password of joerg.hackernews50@thalheim.io on toot.matereal.eu.
    mastodon-hnbot.secrets.password = kinds.external { };
    # License key of the MaxMind account that downloads GeoLite2.
    geoipupdate.secrets.license-key = kinds.external { };
    # The signing key of cache.thalheim.io.
    harmonia-dev.secrets.sign-key-0 = kinds.external { };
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
    # Extra environment of rqbit.
    rqbit.secrets.env = kinds.external { };
    # The ssh key for the build machines of TUM.
    tum-builder.secrets.ssh-key = kinds.external { };
    # The peer knows the public key of this WireGuard key.
    wg-sicily.secrets.private-key = kinds.external { };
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

  groups.bulwark.secrets.session-secret = kinds.random { format = "base64"; };

  # stalwart-provision and stalwart-aliases load credentials of stalwart
  # under the same names.
  hosts.eve.units = {
    stalwart-provision.group = "stalwart";
    stalwart-aliases.group = "stalwart";
  };

  # The names are the credentials of services.stalwart.credentials.
  groups.stalwart.secrets = {
    # One "alias destination" per line, stored by hand for stalwart-aliases.
    aliases = kinds.external { };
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
    # Stored by hand: a key from https://llm.dos.cit.tum.de
    dse-api-key = kinds.external { };
    master-key = mkKind {
      runtimeInputs = [ pkgs.openssl ];
      script = ''
        printf 'sk-%s' "$(openssl rand -hex 32)" > "$out/value"
      '';
    };
    env = kinds.envFile {
      LITELLM_MASTER_KEY = groups.litellm.secrets.master-key;
      P0_API_KEY = groups.litellm.secrets.p0-api-key;
      DSE_API_KEY = groups.litellm.secrets.dse-api-key;
    };
  };
}

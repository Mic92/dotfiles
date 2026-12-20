{ config, pkgs, ... }:
let
  inherit (config.services.matrix-synapse.settings) server_name;
  nginx-vhost = "matrix.thalheim.io";
  element-web-thalheim.io =
    pkgs.runCommand "element-web-with-config" { nativeBuildInputs = [ pkgs.buildPackages.jq ]; }
      ''
        cp -r ${pkgs.element-web} $out
        chmod -R u+w $out
        jq '."default_server_config"."m.homeserver" = { "base_url": "https://${nginx-vhost}:443", "server_name": "${server_name}" }' \
          > $out/config.json < ${pkgs.element-web}/config.json
        ln -s $out/config.json $out/config.${nginx-vhost}.json
      '';
in
{
  services.matrix-synapse = {
    enable = true;
    plugins = [ config.services.matrix-synapse.package.plugins.matrix-synapse-ldap3 ];
    settings = {
      server_name = "thalheim.io";
      public_baseurl = "https://${nginx-vhost}";
      enable_registration = false;
      # Passwords are those of lldap: gomuks cannot log in with the SSO of
      # synapse, only with a password or through MAS.
      password_config = {
        enabled = true;
        localdb_enabled = false;
      };
      modules = [
        {
          module = "ldap_auth_provider.LdapAuthProviderModule";
          config = {
            enabled = true;
            mode = "search";
            uri = "ldap://127.0.0.1:3890";
            base = "ou=people,dc=eve";
            attributes = {
              uid = "uid";
              mail = "mail";
              name = "cn";
            };
            bind_dn = "uid=matrix-synapse,ou=people,dc=eve";
            bind_password_file = "/run/credentials/matrix-synapse.service/ldap-bind-password";
            # Otherwise every service account of lldap would get a Matrix account.
            filter = "(memberOf=cn=matrix,ou=groups,dc=eve)";
          };
        }
      ];
      dynamic_thumbnails = true;
      user_directory.search_all_users = true;
      # MatrixRTC / Element Call
      experimental_features = {
        # Room summary API, needed by Element Call to check call membership
        msc3266_enabled = true;
        # Delayed events, used for reliable call member state cleanup
        msc4140_enabled = true;
      };
      max_event_delay_duration = "24h";
      # Element Call refreshes call member events frequently
      rc_message = {
        per_second = 0.5;
        burst_count = 30;
      };
      rc_delayed_event_mgmt = {
        per_second = 1;
        burst_count = 20;
      };
      max_upload_size = "30M";
      listeners = [
        {
          port = 8043;
          bind_addresses = [ "127.0.0.1" ];
          type = "http";
          tls = false;
          x_forwarded = true;
          resources = [
            {
              names = [
                "client"
                "federation"
              ];
              compress = false;
            }
          ];
        }
      ];
      trusted_key_servers = [ { server_name = "matrix.org"; } ];

      oidc_providers = [
        {
          idp_id = "authelia";
          idp_name = "Authelia";
          issuer = "https://auth.thalheim.io";
          client_id = "synapse";
          client_secret_path = "/run/credentials/matrix-synapse.service/oidc-client-secret";
          scopes = [
            "openid"
            "profile"
            "email"
          ];
          allow_existing_users = true;
          user_profile_method = "userinfo_endpoint";
          user_mapping_provider.config = {
            localpart_template = "{{ user.email.split('@')[0] }}";
            display_name_template = "{{ user.name }}";
            email_template = "{{ user.email }}";
          };
        }
      ];
    };
  };

  # livekit and lk-jwt-service load the same file under a credential name
  # that their modules choose.
  services.bunker-creds.files.livekit-keys = {
    credentials = [ "keys@livekit" ];
    restartUnits = [
      "livekit"
      "lk-jwt-service"
    ];
  };

  services.livekit = {
    enable = true;
    keyFile = config.services.bunker-creds.files.livekit-keys.path;
    openFirewall = true;
    settings.rtc.use_external_ip = true;
  };

  services.lk-jwt-service = {
    enable = true;
    livekitUrl = "wss://${nginx-vhost}/livekit/sfu";
    keyFile = config.services.bunker-creds.files.livekit-keys.path;
    port = 8090;
  };
  # required since lk-jwt-service 0.9; restricts room creation to our users
  systemd.services.lk-jwt-service.environment.LIVEKIT_FULL_ACCESS_HOMESERVERS = server_name;

  services.lldap.ensureGroups = [ "matrix" ];
  services.lldap.ensureUsers.matrix-synapse = {
    passwordFile = "/run/credentials/lldap-ensure.service/ldap-bind-password@matrix-synapse";
    groups = [ "lldap_strict_readonly" ];
  };

  systemd.services.matrix-synapse.after = [ "postgresql.service" ];
  services.postgresql.ensureUsers = [ { name = "matrix-synapse"; } ];

  services.nginx.virtualHosts.${nginx-vhost} = {
    forceSSL = true;
    useACMEHost = "thalheim.io";
    extraConfig = ''
      proxy_set_header Host $host;
      proxy_set_header X-Real-IP $remote_addr;
      proxy_read_timeout 600;
      client_max_body_size 30M;
    '';
    locations."/_matrix".proxyPass = "http://127.0.0.1:8043";
    locations."/_synapse/client".proxyPass = "http://127.0.0.1:8043";

    locations."/livekit/jwt/".proxyPass = "http://127.0.0.1:8090/";
    locations."/livekit/sfu/" = {
      proxyPass = "http://127.0.0.1:7880/";
      proxyWebsockets = true;
    };

    locations."/".root = element-web-thalheim.io;
  };
}

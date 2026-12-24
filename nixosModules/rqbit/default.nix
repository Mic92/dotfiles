{ config, pkgs, ... }:
let
  autheliaLocation = {
    proxyPass = "http://127.0.0.1:9091/api/verify";
    extraConfig = ''
      internal;
      proxy_set_header X-Original-URL $scheme://$http_host$request_uri;
      proxy_set_header X-Forwarded-Method $request_method;
      proxy_set_header X-Forwarded-Proto $scheme;
      proxy_set_header X-Forwarded-Host $http_host;
      proxy_set_header X-Forwarded-Uri $request_uri;
      proxy_set_header X-Forwarded-For $remote_addr;
      proxy_pass_request_body off;
      proxy_set_header Content-Length "";
    '';
  };
  autheliaAuth = ''
    # Authelia forward-auth
    auth_request /authelia;
    auth_request_set $user $upstream_http_remote_user;
    error_page 401 =302 https://auth.thalheim.io/?rd=$scheme://$http_host$request_uri;
  '';
  # Same check, but via HTTP Basic auth (401 instead of redirect) so external
  # players like Infuse and VLC can authenticate with LDAP credentials.
  autheliaBasicLocation = autheliaLocation // {
    proxyPass = "http://127.0.0.1:9091/api/verify?auth=basic";
  };
  autheliaBasicAuth = ''
    auth_request /authelia-basic;
    auth_request_set $user $upstream_http_remote_user;
    add_header WWW-Authenticate 'Basic realm="warez.thalheim.io"' always;
  '';
in
{
  services.rqbit = {
    enable = true;
    package = pkgs.rqbit.overrideAttrs (old: {
      patches = (old.patches or [ ]) ++ [ ./client-identity.patch ];
    });
    peerPort = 50000;
    openFirewall = true;
  };

  # The peer port lies in the ephemeral range: an outgoing connection of
  # another service that happens to get it as source port blocks rqbit's bind.
  boot.kernel.sysctl."net.ipv4.ip_local_reserved_ports" = 50000;

  systemd.services.rqbit.environment = {
    RQBIT_DHT_DISABLE = "true";
    RQBIT_UPNP_PORT_FORWARD_DISABLE = "true";
  };

  systemd.services.rqbit.serviceConfig.EnvironmentFile = [
    config.services.bunker-creds.files.rqbit-env.path
  ];
  services.bunker-creds.files.rqbit-env = {
    credentials = [ "env@rqbit" ];
    restartUnits = [ "rqbit" ];
  };

  # Allow nginx (warez.thalheim.io) to read downloaded files
  users.users.nginx.extraGroups = [ "rqbit" ];

  # WebDAV (PROPFIND) support for Infuse/VLC
  services.nginx.package = pkgs.nginx.override {
    modules = [ pkgs.nginxModules.dav ];
  };

  # Media browser/player over downloads (Authelia protected).
  # Small static webapp optimized for iPad and Android TV.
  services.nginx.appendHttpConfig = ''
    # Path below /files/ on warez.thalheim.io, used to redirect cookie-less
    # clients to the WebDAV vhost.
    map $request_uri $file_path {
      ~^/files(?<rest>/.*)$ $rest;
      default /;
    }
  '';
  services.nginx.virtualHosts."warez.thalheim.io" = {
    useACMEHost = "thalheim.io";
    forceSSL = true;
    root = "${./webapp}";

    locations."/authelia" = autheliaLocation;

    locations."/".extraConfig = ''
      ${autheliaAuth}
    '';

    # Directory listings as JSON for the webapp + range requests for streaming.
    # Clients without an Authelia session cookie (VLC, Infuse, download
    # managers) are redirected to the WebDAV vhost, which offers HTTP Basic
    # auth instead of the login page.
    locations."/files/" = {
      alias = "/var/lib/rqbit/downloads/";
      extraConfig = ''
        # Authelia forward-auth
        auth_request /authelia;
        auth_request_set $user $upstream_http_remote_user;
        error_page 401 =302 https://warez-dav.thalheim.io$file_path;
        autoindex on;
        autoindex_format json;
      '';
    };
  };

  # Read-only WebDAV share for Infuse (iPad/Apple TV) and VLC (Android TV).
  # Log in with the LDAP mail address + password.
  services.nginx.virtualHosts."warez-dav.thalheim.io" = {
    useACMEHost = "thalheim.io";
    forceSSL = true;
    root = "/var/lib/rqbit/downloads";

    locations."/authelia-basic" = autheliaBasicLocation;

    locations."/".extraConfig = ''
      ${autheliaBasicAuth}
      dav_ext_methods PROPFIND OPTIONS;
      autoindex on;
    '';
  };

  # Web UI (rqbit ships one on its HTTP API port)
  services.nginx.virtualHosts."torrent.thalheim.io" = {
    useACMEHost = "thalheim.io";
    forceSSL = true;

    locations."/authelia" = autheliaLocation;

    locations."/".extraConfig = ''
      ${autheliaAuth}
      proxy_pass http://127.0.0.1:3030;
    '';
  };
}

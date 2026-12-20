# gomuks web, a Matrix client: the backend keeps the Matrix session and its
# crypto keys and serves the web app, the Android app connects to it as
# well. The only login is gomuks' own web password, read it with
# `ship secrets get --group gomuks-password --name value`.
{ lib, pkgs, ... }:
let
  domain = "gomuks.thalheim.io";
  port = 29325;

  # gomuks fills in what is missing (token_key, VAPID keys, ...) and writes
  # config.yaml back, and asks for a password on stdin when there is none,
  # so the file stays mutable and preStart merges these keys into it.
  settings = (pkgs.formats.json { }).generate "gomuks-settings.json" {
    web = {
      listen_address = "127.0.0.1:${toString port}";
      username = "joerg";
      # websocket Origin hosts besides the request's own Host
      origin_patterns = [ domain ];
    };
    logging.writers = [
      {
        type = "stdout";
        format = "pretty";
      }
    ];
  };

  package = pkgs.gomuks-web.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [
      # The Android app can register a Web Push (UnifiedPush) endpoint
      # instead of an FCM token.
      ./web-unifiedpush.patch
      # Push rules count members without the bridge bots listed in
      # io.element.functional_members, so bridged DMs match the
      # one-to-one rules and notify.
      ./push-member-count.patch
      # "Copy text" in the message menu, Share only copies a link.
      ./web-copy-text.patch
      # Hovering a reaction shows who reacted.
      ./web-reaction-senders.patch
      # The room search covers all rooms instead of the selected space.
      ./web-search-all-rooms.patch
    ];
  });
in
{
  systemd.services.gomuks = {
    description = "gomuks web, a Matrix client (${domain})";
    wantedBy = [ "multi-user.target" ];
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
    environment.GOMUKS_ROOT = "%S/gomuks";
    path = [ pkgs.yq-go ];
    preStart = ''
      mkdir -p "$STATE_DIRECTORY/config"
      config="$STATE_DIRECTORY/config/config.yaml"
      touch "$config"
      chmod 600 "$config"
      yq -i '
        . * load("${settings}")
        | .web.password_hash = (load_str(strenv(CREDENTIALS_DIRECTORY) + "/password-hash") | trim)
      ' "$config"
    '';
    serviceConfig = {
      ExecStart = lib.getExe package;
      DynamicUser = true;
      StateDirectory = "gomuks";
      StateDirectoryMode = "0700";
      Restart = "always";
      RestartSec = 5;
      CapabilityBoundingSet = "";
      NoNewPrivileges = true;
      PrivateDevices = true;
      PrivateTmp = true;
      ProtectHome = true;
      ProtectSystem = "strict";
      ProtectKernelTunables = true;
      ProtectKernelModules = true;
      ProtectControlGroups = true;
      RestrictAddressFamilies = [
        "AF_INET"
        "AF_INET6"
        "AF_UNIX"
      ];
      RestrictNamespaces = true;
      LockPersonality = true;
      SystemCallArchitectures = "native";
      UMask = "0077";
    };
  };

  services.nginx.virtualHosts.${domain} = {
    useACMEHost = "thalheim.io";
    forceSSL = true;
    locations."/" = {
      proxyPass = "http://127.0.0.1:${toString port}";
      proxyWebsockets = true;
      # the websocket and the SSE stream; media uploads
      extraConfig = ''
        proxy_buffering off;
        client_max_body_size 100M;
      '';
    };
  };
}

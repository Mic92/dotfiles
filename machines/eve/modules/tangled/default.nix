{
  config,
  lib,
  pkgs,
  self,
  ...
}:
let
  # DID of the operator account on pds.thalheim.io. It only exists once the
  # account has been created (`pdsadmin account create`), so the knot and tack
  # stay off until it is filled in.
  ownerDid = "did:plc:h2dscnnfszyr2kugjcmmxof7";

  # Accounts get <name>.thalheim.io handles, which atproto verifies by
  # fetching /.well-known/atproto-did from that host.
  handles = [
    "joerg.thalheim.io"
    "mic92.thalheim.io"
  ];

  # Shown on the knot's homepage.
  ownerHandle = "mic92.thalheim.io";

  index = pkgs.writers.writePython3Bin "tangled-index" { doCheck = false; } (
    builtins.readFile ./index.py
  );

  pdsPort = 3000;
  knotAddr = "127.0.0.1:5555";
  tackAddr = "127.0.0.1:8081";

  proxy = addr: {
    proxyPass = "http://${addr}";
    proxyWebsockets = true;
  };
in
{
  imports = [
    self.inputs.tangled.nixosModules.knot-rs
    self.inputs.tack.nixosModules.default
  ];

  services.bunker-creds.files = {
    bluesky-pds-env = {
      credentials = [ "env@bluesky-pds" ];
      restartUnits = [ "bluesky-pds" ];
    };
    tangled-knot-env = {
      credentials = [ "env@tangled-knot" ];
      restartUnits = [ "knot-rs" ];
    };
  };

  services.bluesky-pds = {
    enable = true;
    pdsadmin.enable = true;
    environmentFiles = [ config.services.bunker-creds.files.bluesky-pds-env.path ];
    settings = {
      PDS_PORT = pdsPort;
      PDS_HOSTNAME = "pds.thalheim.io";
      PDS_SERVICE_HANDLE_DOMAINS = ".thalheim.io";
    };
  };

  services.tangled.knot-rs = lib.mkIf (ownerDid != null) {
    enable = true;
    # "knot" and /var/lib/knot belong to knot-dns on this host.
    user = "tangled-knot";
    stateDir = "/var/lib/tangled-knot";
    environmentFile = config.services.bunker-creds.files.tangled-knot-env.path;
    settings = {
      server = {
        hostname = "knot.thalheim.io";
        admins = [ ownerDid ];
        listen_addr = knotAddr;
      };
      # Nix cannot open SHA-256 repositories, so nixbot could not build them.
      git.object_format = "sha1";
      atproto.plc_directory = "https://plc.directory";
      contact.email = "joerg@thalheim.io";
      xrpc = {
        trusted_proxy_header = "x-forwarded-for";
        trusted_proxies = [
          "127.0.0.1"
          "::1"
        ];
      };
    };
  };

  services.tangled.tack = lib.mkIf (ownerDid != null) {
    enable = true;
    hostname = "tack.thalheim.io";
    listenAddr = tackAddr;
    inherit ownerDid;
    contactEmail = "joerg@thalheim.io";
    environmentFile = config.services.bunker-creds.files.tack-env.path;
    buildkite = {
      org = "nixbot";
      webhookMode = "signature";
    };
  };
  services.bunker-creds.files.tack-env = lib.mkIf (ownerDid != null) {
    credentials = [ "tack-env@nixbot" ];
    restartUnits = [ "tack" ];
  };
  # Static user, so that nginx can read the homepage from the state directory.
  users.users.tangled-index = {
    isSystemUser = true;
    group = "tangled-index";
  };
  users.groups.tangled-index = { };

  systemd.services.tangled-index = lib.mkIf (ownerDid != null) {
    description = "Index the repositories of the knot for its homepage";
    after = [ "knot-rs.service" ];
    environment = {
      KNOT_URL = "http://${knotAddr}";
      KNOT_HOST = "knot.thalheim.io";
      KNOT_SSH_PORT = "2222";
      OWNER_DID = ownerDid;
      OWNER_HANDLE = ownerHandle;
    };
    serviceConfig = {
      Type = "oneshot";
      ExecStart = lib.getExe index;
      User = "tangled-index";
      Group = "tangled-index";
      StateDirectory = "tangled-index";
      StateDirectoryMode = "0755";
    };
  };

  # Each run is one listRepos request unless a repo changed.
  systemd.timers.tangled-index = lib.mkIf (ownerDid != null) {
    wantedBy = [ "timers.target" ];
    # Re-render right after a deployment that changes the page.
    restartTriggers = [ index ];
    timerConfig = {
      OnActiveSec = "1s";
      OnBootSec = "30s";
      OnUnitInactiveSec = "1min";
    };
  };

  systemd.services.tack.environment.TACK_BUILDKITE_API_URL = "https://nixbot.thalheim.io/buildkite";

  services.nginx.virtualHosts = {
    "pds.thalheim.io" = {
      forceSSL = true;
      useACMEHost = "thalheim.io";
      locations."/" = proxy "127.0.0.1:${toString pdsPort}";
      # The firehose is a websocket that stays silent between commits;
      # the default 60s read timeout made every relay reconnect in a loop.
      extraConfig = ''
        client_max_body_size 300m;
        proxy_read_timeout 1d;
        proxy_send_timeout 1d;
      '';
    };
  }
  // lib.genAttrs handles (_: {
    forceSSL = true;
    useACMEHost = "thalheim.io";
    locations."= /.well-known/atproto-did" = proxy "127.0.0.1:${toString pdsPort}";
  })
  // lib.optionalAttrs (ownerDid != null) {
    "knot.thalheim.io" = {
      forceSSL = true;
      useACMEHost = "thalheim.io";
      locations."/" = proxy knotAddr;
      locations."= /" = {
        root = "/var/lib/tangled-index";
        tryFiles = "/index.html =404";
        # Revalidate, so a push shows up on the next visit.
        extraConfig = ''add_header Cache-Control "no-cache";'';
      };
      # Git pushes and LFS uploads go through here.
      extraConfig = "client_max_body_size 0;";
    };
    # No redirects: knot2 and the Tangled web app refuse to follow them.
    "tack.thalheim.io" = {
      onlySSL = true;
      useACMEHost = "thalheim.io";
      locations."/" = proxy tackAddr;
    };
  };
}

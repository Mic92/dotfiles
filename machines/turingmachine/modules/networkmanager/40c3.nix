{ pkgs, ... }:
let
  isrgRootX1 = pkgs.fetchurl {
    url = "https://letsencrypt.org/certs/isrgrootx1.pem";
    sha256 = "1la36n2f31j9s03v847ig6ny9lr875q3g7smnq33dcsmf2i5gd92";
  };
in
{
  # https://events.ccc.de/congress/2026/infos/network_dot1x_settings/
  networking.networkmanager.ensureProfiles.profiles."40C3" = {
    connection = {
      id = "40C3";
      uuid = "c80101e2-7b99-4511-846b-2388eb86a5ad";
      type = "wifi";
    };
    wifi = {
      mode = "infrastructure";
      ssid = "40C3";
    };
    wifi-security = {
      auth-alg = "open";
      key-mgmt = "wpa-eap";
    };
    "802-1x" = {
      eap = "ttls;";
      # Public credentials; unlike outboundonly, inbound traffic is not firewalled
      anonymous-identity = "40C3";
      identity = "40C3";
      password = "40C3";
      phase2-auth = "pap";
      altsubject-matches = "DNS:radius.c3noc.net";
      ca-cert = "${isrgRootX1}";
    };
    ipv4.method = "auto";
    ipv6 = {
      addr-gen-mode = "default";
      method = "auto";
    };
  };
}

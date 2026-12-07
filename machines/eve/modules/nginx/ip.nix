{ pkgs, ... }:
let
  db = "/var/lib/GeoIP/GeoLite2-City.mmdb";
  http = pkgs.writeText "geoip-http.conf" ''
    geoip2 ${db} {
      auto_reload 1d;
      $geoip2_latitude location latitude;
      $geoip2_longitude location longitude;
      $geoip2_city city names en;
    }
  '';
  server = pkgs.writeText "geoip-server.conf" ''
    location = /geo {
      default_type text/plain;
      return 200 "$geoip2_latitude,$geoip2_longitude,$geoip2_city\n";
    }
  '';
in
{
  services.nginx = {
    additionalModules = [ pkgs.nginxModules.geoip2 ];
    # nginx refuses to start when a geoip2 database is missing, which it is
    # until MaxMind has answered once. The lookup is therefore only linked
    # into /run when the database exists; a glob may match nothing.
    appendHttpConfig = ''
      include /run/nginx-geoip/http*.conf;
    '';
    virtualHosts."ip.thalheim.io" = {
      useACMEHost = "thalheim.io";
      forceSSL = true;
      extraConfig = ''
        include /run/nginx-geoip/server*.conf;
      '';
      locations."/".extraConfig = ''
        default_type text/plain;
        return 200 "$remote_addr\n";
      '';
    };
  };

  services.geoipupdate = {
    enable = true;
    settings = {
      AccountID = 1464468;
      EditionIDs = [ "GeoLite2-City" ];
      LicenseKey = "/run/credentials/geoipupdate.service/license-key";
    };
  };

  systemd.paths.nginx-geoip = {
    wantedBy = [ "multi-user.target" ];
    pathConfig.PathExists = db;
  };

  systemd.services.nginx-geoip = {
    description = "Let nginx look up where a client is";
    after = [ "nginx.service" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      RuntimeDirectory = "nginx-geoip";
    };
    script = ''
      ln -sf ${http} /run/nginx-geoip/http.conf
      ln -sf ${server} /run/nginx-geoip/server.conf
      systemctl try-reload-or-restart nginx.service
    '';
  };
}

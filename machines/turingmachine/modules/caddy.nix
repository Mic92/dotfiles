{ pkgs, ... }:
let
  conf = pkgs.writeText "Caddyfile" ''
    http://0.0.0.0:8080 {
      file_server /* browse {
        root /home/joerg/web
      }
    }

    # My watch talks to the voice assistant, which asks for a token.
    https://turingmachine.r:8766 {
      tls {
        issuer acme {
          dir https://ca.r/acme/acme/directory
          disable_tlsalpn_challenge
        }
      }
      reverse_proxy 127.0.0.1:8765
    }
  '';
in
{
  # 80 is for the ACME challenge.
  networking.firewall.interfaces."tinc.retiolum".allowedTCPPorts = [
    80
    8766
  ];

  systemd.services.caddy = {
    description = "Caddy web server";
    after = [ "network.target" ];
    wantedBy = [ "multi-user.target" ];
    serviceConfig = {
      ExecStart = "${pkgs.caddy}/bin/caddy run --config=${conf} --adapter caddyfile";
      User = "joerg";
      AmbientCapabilities = "cap_net_bind_service";
    };
  };
}

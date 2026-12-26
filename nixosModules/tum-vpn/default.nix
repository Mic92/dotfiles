{ pkgs, lib, ... }:
{
  # The user name and the password come from the secret bunker, see
  # bunker/workstation.nix. The configuration names their file.
  environment.systemPackages = [
    (pkgs.writeScriptBin "openvpn-tum" ''
      ${lib.optionalString pkgs.stdenv.hostPlatform.isLinux ''
        export PATH=$PATH:${pkgs.iproute2}/bin
      ''}
      exec "${pkgs.openvpn}/bin/openvpn" ${./vpn-il1-standard.ovpn}
    '')
  ];
}

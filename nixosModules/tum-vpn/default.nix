{ pkgs, lib, ... }:
{
  environment.systemPackages = [
    (pkgs.writeScriptBin "openvpn-tum" ''
      ${lib.optionalString pkgs.stdenv.hostPlatform.isLinux ''
        export PATH=$PATH:${pkgs.iproute2}/bin
      ''}
      exec "${pkgs.openvpn}/bin/openvpn" ${./vpn-il1-standard.ovpn}
    '')
  ];

  # The user name and the password, which the configuration reads. NixOS
  # and nix-darwin name the option differently.
  services.bunker-creds.files.tum-vpn-auth =
    if pkgs.stdenv.hostPlatform.isDarwin then
      { credential = "auth@tum-vpn"; }
    else
      { credentials = [ "auth@tum-vpn" ]; };
}

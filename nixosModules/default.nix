{
  self,
  lib,
  pkgs,
  ...
}:
{
  srvos.flake = self;
  _module.args.fleet = import ../machines/fleet.nix;
  documentation.info.enable = false;

  security.sudo.execWheelOnly = lib.mkForce false;
  programs.nano.enable = false;

  environment.systemPackages = [
    pkgs.gitMinimal
    pkgs.jq
    pkgs.tcpdump
  ];

  # Hosts answer to <host>.local, one of the names in their ssh certificate.
  systemd.network.networks."99-ethernet-default-dhcp".networkConfig.MulticastDNS = lib.mkDefault true;
  systemd.network.networks."99-wireless-client-dhcp".networkConfig.MulticastDNS = lib.mkDefault true;
  networking.firewall.allowedUDPPorts = [ 5353 ];

  # Use memory more efficiently at the cost of some compute
  zramSwap.enable = true;

  imports = [
    ./bunker.nix
    ./borgbackup.nix
    ./sshd.nix
    ./emergency-access
    ./tor.nix
    ./root-password.nix
    ./wireguard.nix
    ./nix-path.nix
    ./nix-grpc-cert.nix
    ./acme.nix
    ./nix-daemon.nix
    ./minimal-docs.nix
    ./nftables.nix
    ./nginx.nix
    ./i18n.nix
    ./zfs.nix
    ./thermald.nix
    ./fhs-compat.nix
    ./update-prefetch.nix

    self.inputs.srvos.nixosModules.common
    self.inputs.srvos.nixosModules.mixins-telegraf
    self.inputs.srvos.nixosModules.mixins-nix-experimental
    { networking.firewall.interfaces."tinc.retiolum".allowedTCPPorts = [ 9273 ]; }
    self.inputs.srvos.nixosModules.mixins-trusted-nix-caches

    ./retiolum.nix
    self.inputs.kartei.nixosModules.retiolum
    self.inputs.kartei.nixosModules.ca
  ];
}

{ pkgs, ... }:
let
  # 1.6.12 segfaults wireplumber when an LE Audio device connects.
  # Drop once nixpkgs has 1.6.13.
  pipewire = pkgs.pipewire.overrideAttrs (old: {
    version = "1.6.12-unstable-2026-12-14";
    src = pkgs.fetchFromGitLab {
      domain = "gitlab.freedesktop.org";
      owner = "pipewire";
      repo = "pipewire";
      rev = "a4c6c3722aa577645e2181cefa3a12cfdfbcd132";
      hash = "sha256-iITWSs+CFnVtfBA2fQ5u6jh0T+2XAhcVyjJ9cwtJXeA=";
    };
    patches = (old.patches or [ ]) ++ [
      # Not on the 1.6 branch: wait for the device settings before negotiating BAP.
      ./pipewire-defer-bap-select-properties.patch
    ];
  });
in
{
  # LE Audio (BAP/LC3) needs the experimental ISO socket support.
  # ControllerMode stays "dual": Beats Flex is BR/EDR only.
  # https://gitlab.freedesktop.org/pipewire/pipewire/-/wikis/LE-Audio-+-LC3-support
  hardware.bluetooth.settings.General = {
    Experimental = true;
    KernelExperimental = true;
  };

  services.pipewire.package = pipewire;
  # wireplumber loads the bluez5 plugin from the pipewire it was built against.
  services.pipewire.wireplumber.package = pkgs.wireplumber.override { inherit pipewire; };
}

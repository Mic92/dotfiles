# The secret bunker for the machines of this repo. ship.nix places it here.
{
  services.bunker = {
    port = 4433;
    openFirewall = true;
  };
}

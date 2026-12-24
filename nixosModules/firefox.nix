# Firefox as the default browser, with an ad blocker and our password manager.
{ lib, ... }:
let
  bitwarden = "{446900e4-71c2-419f-a6a7-df9c091e268b}";
  fromStore = name: {
    install_url = "https://addons.mozilla.org/firefox/downloads/latest/${name}/latest.xpi";
    installation_mode = "normal_installed";
  };
in
{
  programs.firefox = {
    enable = true;
    policies = {
      ExtensionSettings = {
        "uBlock0@raymondhill.net" = fromStore "ublock-origin";
        ${bitwarden} = fromStore "bitwarden-password-manager";
      };
      "3rdparty".Extensions.${bitwarden}.environment.base = "https://bitwarden.thalheim.io";
    };
  };

  # The browser launcher in the panel of Plasma follows this. Without it
  # Chromium is picked.
  xdg.mime.defaultApplications = lib.genAttrs [
    "application/xhtml+xml"
    "text/html"
    "x-scheme-handler/http"
    "x-scheme-handler/https"
  ] (_: "firefox.desktop");
}

{ ... }:

{
  programs.firefox = {
    enable = true;
    configPath = ".mozilla/firefox";
    policies.ExtensionSettings."{d10d0bf8-f5b5-c8b4-a8b2-2b9879e08c5d}" = {
      installation_mode = "force_installed";
      install_url = "https://addons.mozilla.org/firefox/downloads/latest/adblock-plus/latest.xpi";
    };
  };
}

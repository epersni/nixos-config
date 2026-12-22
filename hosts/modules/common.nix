{ pkgs, ... }:

{
  nix.settings.experimental-features = [ "nix-command" "flakes" ];

  networking.networkmanager.enable = true;
  time.timeZone = "Europe/Stockholm";

  services.xserver.xkb = {
    layout = "se";
    variant = "";
    options = "caps:none";
  };
  console.keyMap = "sv-latin1";

  services.printing.enable = true;
  security.rtkit.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    pulse.enable = true;
  };

  nixpkgs.config.allowUnfree = true;

  # Keep basic tools available to root and for system recovery.
  environment.systemPackages = with pkgs; [
    git
    tree
    vim
    wget
  ];
}

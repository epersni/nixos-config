# Edit this configuration file to define what should be installed on
# your system.  Help is available in the configuration.nix(5) man page
# and in the NixOS manual (accessible by running ‘nixos-help’).

{ config, pkgs, ... }:

{
  imports = [
    ./hardware-configuration.nix
    ../modules/audio_pipewire.nix
    ../modules/base_packages.nix
    ../modules/locale_swedish.nix
    ../modules/networking.nix
    ../modules/nix.nix
    ../modules/xmonad.nix
  ];
  boot.loader.grub.enable = true;
  boot.loader.grub.device = "/dev/sda";
  boot.loader.grub.useOSProber = true;
  networking.hostName = "nicklasdev";
  i18n.defaultLocale = "en_US.UTF-8";
  i18n.extraLocaleSettings = {
    LC_ADDRESS = "sv_SE.UTF-8";
    LC_IDENTIFICATION = "sv_SE.UTF-8";
    LC_MEASUREMENT = "sv_SE.UTF-8";
    LC_MONETARY = "sv_SE.UTF-8";
    LC_NAME = "sv_SE.UTF-8";
    LC_NUMERIC = "sv_SE.UTF-8";
    LC_PAPER = "sv_SE.UTF-8";
    LC_TELEPHONE = "sv_SE.UTF-8";
    LC_TIME = "sv_SE.UTF-8";
  };
  #services.xserver.displayManager.default
  #services.xserver.displayManager.gdm.enable = true;
  services.xserver.desktopManager.gnome.enable = true;
  services.printing.drivers = with pkgs; [
    gutenprint # generic drivers
    cups-bjnp # Canon network backend
    hplip # doesn’t hurt, covers some PCL printers
  ];
  hardware.pulseaudio.enable = false;
  users.users.nicklas = {
    isNormalUser = true;
    description = "nicklas";
    hashedPassword =
      "$6$e6GlX5UE4LWJc151$gk3Lj/nGKkqRlBcXuT/eacIQ48EpvYsGlTd1dxcDCtkG0QQPzia2FbVCAHMmDkwies60r4O64MfR1ZpoOIM7e.";
    extraGroups = [ "networkmanager" "wheel" ];
  };
  # Enables printers
  services.avahi = {
    enable = true;
    nssmdns4 = true;
    openFirewall = true;
  };
  services.openssh.enable = true;
  system.stateVersion = "24.05";
}

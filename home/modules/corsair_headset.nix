{ pkgs, ... }:

{
  home.packages = [ pkgs.pulseaudio ];

  programs.xmonadConfig.extraKeybindings = [
    ''("<XF86AudioRaiseVolume>", spawn "${pkgs.pulseaudio}/bin/pactl set-sink-volume @DEFAULT_SINK@ +5%")''
    ''("<XF86AudioLowerVolume>", spawn "${pkgs.pulseaudio}/bin/pactl set-sink-volume @DEFAULT_SINK@ -5%")''
  ];
}

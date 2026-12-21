{ pkgs, ... }:

{
  home.packages = with pkgs; [
    bc
    dmenu
    gedit
    tree
    vlc
    wget
  ];
}

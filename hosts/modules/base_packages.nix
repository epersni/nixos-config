{ pkgs, ... }:

{
  # Keep basic tools available to root and for system recovery.
  environment.systemPackages = with pkgs; [
    git
    tree
    vim
    wget
  ];
}

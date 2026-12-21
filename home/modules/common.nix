{ ... }:

{
  imports = [
    ./bash.nix
    ./vim.nix
    ./git.nix
    # ./xresources.nix
    ./terminal.nix
    ./screen.nix
    ./packages.nix
  ];

  programs.home-manager.enable = true;
}

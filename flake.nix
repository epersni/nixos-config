{
  description = "My NixOS + Home Manager configurations";

  inputs = {
    nixpkgs-desktop.url = "github:NixOS/nixpkgs/nixos-24.05";
    nixpkgs-26_11.url = "github:NixOS/nixpkgs/nixos-26.11";
    home-manager.url = "github:nix-community/home-manager/release-26.11";
    home-manager.inputs.nixpkgs.follows = "nixpkgs-26_11";
  };

  outputs = { self, nixpkgs-desktop, nixpkgs-26_11, home-manager, ... }:
    let
      system = "x86_64-linux";
      mkHomeConfiguration = hostModule:
        home-manager.lib.homeManagerConfiguration {
          pkgs = import nixpkgs-26_11 { inherit system; };
          modules = [ hostModule ];
        };
    in {
      nixosConfigurations = {
        desktop = nixpkgs-desktop.lib.nixosSystem {
          inherit system;
          modules = [
            ./hosts/desktop/configuration.nix
          ];
        };
        thinkpad = nixpkgs-26_11.lib.nixosSystem {
          inherit system;
          modules = [
            ./hosts/thinkpad/configuration.nix
          ];
        };
      };

      homeConfigurations = {
        "nicklas@desktop" = mkHomeConfiguration ./home/profiles/desktop.nix;
        "nicklas@thinkpad" = mkHomeConfiguration ./home/profiles/thinkpad.nix;
      };
    };
}

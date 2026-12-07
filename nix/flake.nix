{
  description = "Valentin’s nix darwin flake";
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    # Check https://status.nixos.org
    nix-darwin.url = "github:nix-darwin/nix-darwin/master";
    nix-darwin.inputs.nixpkgs.follows = "nixpkgs";

    # Home-manager stuff
    home-manager.url = "github:nix-community/home-manager/master";
    home-manager.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs =
    {
      self,
      nixpkgs,
      nix-darwin,
      home-manager,
      ...
    }:
    let
      system = "aarch64-darwin";
      pkgs = nixpkgs.legacyPackages.${system};
      username = "valentinmouret";

      mkHost =
        { hostModule, homeModule }:
        nix-darwin.lib.darwinSystem {
          specialArgs = { inherit self; };
          modules = [
            ./modules/darwin.nix
            hostModule
            home-manager.darwinModules.home-manager
            {
              home-manager.useGlobalPkgs = true;
              home-manager.useUserPackages = true;
              home-manager.backupFileExtension = "before-nix";
              home-manager.users.${username} = import homeModule;
            }
          ];
        };
    in
    {
      # Build with:
      # $ sudo darwin-rebuild switch --flake .#<host>
      darwinConfigurations."Valentins-MacBook-Pro" = mkHost {
        hostModule = ./hosts/m1-codex.nix;
        homeModule = ./home/m1-codex.nix;
      };

      darwinConfigurations."Valentins-MacBook-Pro-2" = mkHost {
        hostModule = ./hosts/mbp2.nix;
        homeModule = ./home/mbp2.nix;
      };

      formatter.${system} = pkgs.nixfmt;

      checks.${system}.wt-syntax = pkgs.runCommand "wt-syntax" { } ''
        ${pkgs.bash}/bin/bash -n ${./scripts/wt}
        touch $out
      '';
    };
}

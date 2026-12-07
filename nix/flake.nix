{
  description = "Valentin’s nix darwin flake";
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    # Check https://status.nixos.org
    nix-darwin.url = "github:nix-darwin/nix-darwin/nix-darwin-26.11";
    nix-darwin.inputs.nixpkgs.follows = "nixpkgs";

    # Home-manager stuff
    home-manager.url = "github:nix-community/home-manager/master";
    home-manager.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs = { self, nix-darwin, home-manager, ... }: {
    darwinConfigurations."Valentins-MacBook-Pro" = nix-darwin.lib.darwinSystem {
      specialArgs = { inherit self; };
      modules = [
        ./modules/darwin.nix
        ./hosts/m1-codex.nix
        home-manager.darwinModules.home-manager
        {
          home-manager.useGlobalPkgs = true;
          home-manager.useUserPackages = true;
          home-manager.backupFileExtension = "before-nix";
          home-manager.users.valentinmouret = import ./home.nix;
        }
      ];
    };
    darwinPackages = self.darwinConfigurations."Valentins-MacBook-Pro".pkgs;
  };
}

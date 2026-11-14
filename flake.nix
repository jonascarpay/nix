{
  description = "nixos";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
    unstable.url = "github:NixOS/nixpkgs";
    nixos-hardware.url = "github:NixOS/nixos-hardware";
    home-manager = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    freqle = {
      url = "github:jonascarpay/freqle";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    dmmono = {
      url = "github:jonascarpay/dm-mono-patched";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nix-darwin = {
      url = "github:LnL7/nix-darwin";
      inputs.nixpkgs.follows = "unstable";
    };
    niri-flake = {
      url = "github:sodiboo/niri-flake"; # https://github.com/sodiboo/niri-flake/issues/1365
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.nixpkgs-stable.follows = "nixpkgs";
    };
    wallpapers = {
      url = "github:jonascarpay/Wallpapers";
      flake = false;
    };
    nix-index-database = {
      url = "github:nix-community/nix-index-database";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    jj-starship = {
      url = "github:dmmulroy/jj-starship";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    bootvine = {
      url = "git+https://codeberg.org/wvhulle/bootvine";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = inputs:
    let

      mkNixosSystem = { system, module }: inputs.nixpkgs.lib.nixosSystem {
        inherit system;
        modules = [ module ];
        specialArgs.unstable = import inputs.unstable { inherit system; config.allowUnfree = true; };
        specialArgs.inputs = inputs;
      };

      mkDarwinSystem = { system, module }: inputs.nix-darwin.lib.darwinSystem {
        modules = [
          module
        ];
        specialArgs.unstable = import inputs.unstable { inherit system; };
        specialArgs.inputs = inputs;
      };

    in
    {
      homeManagerModules = {
        home = import ./home;
        desktop = import ./desktop;
        vim = import ./home/vim;
      };

      darwinConfigurations.bagel = mkDarwinSystem {
        system = "aarch64-darwin";
        module = ./machines/bagel;
      };

      nixosConfigurations.norf = mkNixosSystem {
        system = "x86_64-linux";
        module = ./machines/norf;
      };

      nixosConfigurations.dumpling = mkNixosSystem {
        system = "aarch64-linux";
        module = ./machines/dumpling;
      };

      nixosConfigurations.dumple = mkNixosSystem {
        system = "aarch64-linux";
        module = ./machines/dumple;
      };

      nixosConfigurations.onigiri = mkNixosSystem {
        system = "aarch64-linux";
        module = ./machines/onigiri;
      };

      nixosConfigurations.mochi = mkNixosSystem {
        system = "x86_64-linux";
        module = ./machines/mochi;
      };
    };
}

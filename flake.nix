{
  description = "NixOS system configuration(s)";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    #netskope-light = {
    #  url = "path:./netskope";
    #  inputs.nixpkgs.follows = "nixpkgs";
    #};
  };

  outputs = { nixpkgs, ... }@inputs: {
    nixosConfigurations.amdpc = nixpkgs.lib.nixosSystem {
      system = "x86_64-linux";
      modules = [ ./nixos/amdpc/configuration.nix ];
    };
    nixosConfigurations.acer  = nixpkgs.lib.nixosSystem {
      system = "x86_64-linux";
      specialArgs = {
        inherit inputs;
	essential = true;
        slow = false;
      };
      modules = [./nixos/acer/configuration.nix ];
    };
  };
}

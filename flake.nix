{
  description = "etu/nixpkgs";

  # Add all your dependencies here
  inputs = {
    # Packages for the NixOS hosts. The -small channel advances as soon as a
    # smaller set of NixOS tests and builds pass, so fixes land sooner.
    nixpkgs.url = "github:NixOS/nixpkgs?ref=nixos-unstable-small";

    # Packages for the nix-darwin hosts. nixos-unstable(-small) doesn't wait
    # for the darwin builds, nixpkgs-unstable does (and is what nix-darwin
    # recommends with its master branch).
    nixpkgs-darwin.url = "github:NixOS/nixpkgs?ref=nixpkgs-unstable";

    # Hardware
    nixos-hardware.url = "github:nixos/nixos-hardware";
    nixos-hardware.inputs.nixpkgs.follows = "nixpkgs";

    # Secrets
    agenix.url = "github:ryantm/agenix";
    agenix.inputs.nixpkgs.follows = "nixpkgs";

    # Flake layout
    blueprint.url = "github:numtide/blueprint";
    blueprint.inputs.nixpkgs.follows = "nixpkgs";

    # Deployments
    deploy-rs.url = "github:serokell/deploy-rs";
    deploy-rs.inputs.nixpkgs.follows = "nixpkgs";

    # Disk layouts
    disko.url = "github:nix-community/disko";
    disko.inputs.nixpkgs.follows = "nixpkgs";

    # Emacs packages
    emacs-overlay.url = "github:nix-community/emacs-overlay";
    emacs-overlay.inputs.nixpkgs.follows = "nixpkgs";
    emacs-overlay.inputs.nixpkgs-stable.follows = "nixpkgs";

    # Home-manager
    home-manager.url = "github:nix-community/home-manager";
    home-manager.inputs.nixpkgs.follows = "nixpkgs";

    # Home-manager for the nix-darwin hosts, following nixpkgs-darwin
    home-manager-darwin.url = "github:nix-community/home-manager";
    home-manager-darwin.inputs.nixpkgs.follows = "nixpkgs-darwin";

    # Impermanence
    impermanence.url = "github:nix-community/impermanence";
    impermanence.inputs.nixpkgs.follows = "nixpkgs";
    impermanence.inputs.home-manager.follows = "home-manager";

    # ip-elis-nu
    ip-elis-nu.url = "github:etu/ip.elis.nu";
    ip-elis-nu.inputs.nixpkgs.follows = "nixpkgs";

    # nix-darwin
    nix-darwin.url = "github:nix-darwin/nix-darwin";
    nix-darwin.inputs.nixpkgs.follows = "nixpkgs-darwin";

    # NUR
    nur.url = "github:nix-community/NUR";
    nur.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs =
    inputs:
    let
      # Systems to generate per-system outputs for. Blueprint's default list
      # also includes x86_64-darwin, which nixpkgs 26.11 no longer supports.
      systems = [
        "aarch64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ];
    in

    # Call a library function to do a recursive merge to blueprint
    # with my own attributes.
    inputs.nixpkgs.lib.attrsets.recursiveUpdate

      # Load blueprint. Passing the source as a path (instead of the default
      # `inputs.self`) makes blueprint export modules as paths rather than
      # store path strings, which `nix flake check` on Determinate Nix
      # rejects ("isFunctionOrAttrs" failed).
      (inputs.blueprint {
        inherit inputs systems;
        prefix = ./.;
      })

      # And declare my own things that gets recursively merged with
      # blueprint so they don't overwrite each other.
      (
        let
          # Functions to create deployable nodes with deploy-rs
          mkDeploy =
            {
              name,
              hostname ? name,
              sshUser ? "root",
              system ? "x86_64-linux",
            }:
            {
              inherit sshUser hostname;
              profiles.system.path =
                inputs.deploy-rs.lib.${system}.activate.nixos
                  inputs.self.nixosConfigurations.${name};
            };

          # Declare deployable nodes
          deploy.nodes = {
            server-main-elis = mkDeploy { name = "server-main-elis"; };
            vps06 = mkDeploy { name = "vps06"; };
          };

          # This is highly advised, and will prevent many possible mistakes
          checks = inputs.nixpkgs.lib.genAttrs systems (
            system: inputs.deploy-rs.lib.${system}.deployChecks deploy
          );
        in
        {
          inherit deploy checks;

          # Alias the live iso to a package.
          packages.x86_64-linux.iso = inputs.self.nixosConfigurations.live-iso.config.system.build.isoImage;
        }
      );
}

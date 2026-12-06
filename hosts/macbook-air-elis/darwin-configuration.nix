# MacBook Air M5 managed with nix-darwin.
#
# Initial bootstrap (Nix must already be installed):
# 1. Move away the files nix-darwin wants to manage:
#    $ sudo mv /etc/nix/nix.conf /etc/nix/nix.conf.before-nix-darwin
# 2. Activate the configuration:
#    $ sudo nix --extra-experimental-features 'nix-command flakes' run nix-darwin -- switch --flake .#macbook-air-elis
#
# Later deployments:
# $ just activate
{ flake, ... }:
{
  imports = [
    # Import my default modules
    flake.darwinModules.default
  ];

  nixpkgs.hostPlatform = "aarch64-darwin";

  # Set the hostname so darwin-rebuild picks this configuration by default.
  networking.hostName = "macbook-air-elis";
  networking.computerName = "macbook-air-elis";
  networking.localHostName = "macbook-air-elis";

  # My module settings
  etu = {
    # Used for backwards compatibility of my user's home-manager config, read
    # the release notes before changing.
    stateVersion = "26.11";

    user.username = "elishirwing";
    user.restow.enable = true;

    # Use zoxide for cd in fish.
    base.fish.enableUserZoxideCd = true;

    # Homebrew for apps nixpkgs lacks, see modules/darwin/base/homebrew.
    base.homebrew = {
      enable = true;
      taps = [
        {
          name = "fltman/tap";
          trusted = true;
        }
      ];
      casks = [
        "fltman/tap/jammer" # Jämmer, transcript-based podcast editor
      ];
    };

    # Build the x86_64-linux hosts on server-main-elis, see
    # modules/darwin/base/nix. Needs ~/.ssh/nix-builder to exist.
    base.nix.remoteBuilds = true;
    development.claude-code.enable = true;
    development.direnv.enable = true;
    development.git.enable = true;
    development.vscode.enable = true;
    graphical.aerospace.enable = true;
    graphical.fdm-printing.enable = true;
    graphical.ghostty.enable = true;
    graphical.theme.enable = true;
  };

  # Used for backwards compatibility, read the changelog before changing.
  # $ darwin-rebuild changelog
  system.stateVersion = 6;
}

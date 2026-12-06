{
  config,
  lib,
  ...
}:
let
  cfg = config.etu.base.homebrew;
in
{
  options.etu.base.homebrew = {
    enable = lib.mkEnableOption "Homebrew packages managed by nix-darwin";

    taps = lib.mkOption {
      type = lib.types.listOf (lib.types.either lib.types.str lib.types.attrs);
      default = [ ];
      example = [
        {
          name = "owner/tap";
          trusted = true;
        }
      ];
      description = ''
        Extra Homebrew taps. Since Homebrew 6, casks and formulae from
        third-party taps only load from trusted taps, so use the attribute
        form with `trusted = true` for those.
      '';
    };

    casks = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Homebrew casks (GUI apps) to install.";
    };

    brews = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Homebrew formulae to install; prefer nixpkgs for CLI tools.";
    };
  };

  config = lib.mkIf cfg.enable {
    # nix-darwin generates a Brewfile and runs `brew bundle` on activation.
    # It doesn't install Homebrew itself; install it once from https://brew.sh.
    # Until then, a nix-darwin check aborts the whole activation.
    homebrew = {
      enable = true;
      inherit (cfg) taps casks brews;

      # Put brew on PATH and add its completions in fish.
      enableFishIntegration = true;

      # Fail activation if anything is installed that isn't listed here,
      # instead of silently removing it. Switch to "zap" once everything
      # is declared.
      onActivation.cleanup = "check";
    };
  };
}

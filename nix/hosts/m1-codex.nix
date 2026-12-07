# `Valentins-MacBook-Pro` (M1 MBP, codex machine).
{ pkgs, ... }:
{
  # nix-darwin owns the Nix daemon here, so GC and optimisation are native
  # options rather than launchd daemons.
  nix.settings.experimental-features = "nix-command flakes";
  nix.optimise.automatic = true;
  nix.gc = {
    automatic = true;
    interval = {
      Weekday = 0;
      Hour = 3;
      Minute = 15;
    };
    options = "--delete-older-than 14d";
  };

  fonts.packages = with pkgs; [
    iosevka
    jetbrains-mono
  ];

  homebrew = {
    onActivation.cleanup = "none";
    brews = [
      {
        name = "postgresql@14";
        restart_service = false;
        link = true;
      }
    ];
    # reMarkable.app is installed outside Homebrew (no cask available).
    casks = [
      "antigravity-cli"
      "bitwarden"
      "dozer"
      "figma"
      "karabiner-elements"
      "ollama-app"
      "raycast"
      "rectangle"
      "rex-app" # Rex terminal for coding agents (Superlogical)
    ];
  };

  networking.dns = [
    "1.1.1.1"
    "1.0.0.1"
  ];
}

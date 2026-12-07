{ pkgs, self, ... }:
{
  environment.pathsToLink = [ "/share/zsh" ];

  fonts.packages = with pkgs; [
    iosevka
    jetbrains-mono
    nerd-fonts.jetbrains-mono
  ];

  # Auto upgrade nix package and the daemon service.
  # nix.package = pkgs.nix;

  # Necessary for using flakes on this system.
  nix.settings.experimental-features = "nix-command flakes";
  nix.optimise.automatic = true;
  nix.gc = {
    automatic = true;
    interval = { Weekday = 0; Hour = 3; Minute = 15; };
    options = "--delete-older-than 14d";
  };

  # Create /etc/zshrc that loads the nix-darwin environment.
  programs.zsh = {
    enable = true; # default shell on catalina
    enableFzfCompletion = true;
    enableFzfGit = true;
    enableFzfHistory = true;
    enableSyntaxHighlighting = true;
  };

  # Tailscale is managed via the tailscale-app Homebrew cask (avoid dual-daemon mismatch).
  # PostgreSQL 14 data and running service belong to Homebrew below.

  # Set Git commit hash for darwin-version.
  system.configurationRevision = self.rev or self.dirtyRev or null;

  # Used for backwards compatibility, please read the changelog before changing.
  # $ darwin-rebuild changelog
  system.stateVersion = 4;

  system.defaults.".GlobalPreferences"."com.apple.mouse.scaling" = 10.0;
  system.defaults.NSGlobalDomain.AppleInterfaceStyleSwitchesAutomatically = true;
  system.defaults.NSGlobalDomain.InitialKeyRepeat = null;
  system.defaults.NSGlobalDomain.KeyRepeat = null;

  system.defaults.NSGlobalDomain.NSAutomaticCapitalizationEnabled = false;
  system.defaults.NSGlobalDomain.NSAutomaticSpellingCorrectionEnabled = false;
  system.defaults.NSGlobalDomain."com.apple.mouse.tapBehavior" = 1;
  system.defaults.NSGlobalDomain."com.apple.trackpad.scaling" = 100.0;

  system.defaults.dock.autohide = true;
  system.defaults.trackpad.Clicking = true;
  system.keyboard.enableKeyMapping = true;
  system.keyboard.remapCapsLockToControl = true;

  homebrew = {
    onActivation = {
      autoUpdate = false;
      upgrade = false;
      cleanup = "none";
    };
    enable = true;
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
      "claude"
      "cyberduck"
      "discord"
      "dozer"
      "figma"
      "ghostty"
      "google-chrome"
      "hey-desktop"
      "karabiner-elements"
      "linear"
      "notion"
      "ollama-app"
      "orbstack"
      "postico"
      "raycast"
      "rectangle"
      "rex-app" # Rex terminal for coding agents (Superlogical)
      "signal"
      "slack"
      "tailscale-app"
      "whatsapp"
    ];
  };

  networking = {
    knownNetworkServices = [ "Wi-Fi" ];
    dns = [
      "1.1.1.1"
    ];
  };
}

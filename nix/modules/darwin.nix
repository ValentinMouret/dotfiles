# System configuration shared by every macOS host.
#
# Host files (`hosts/*.nix`) declare only what differs: the Nix daemon model,
# Homebrew manifest, DNS, hostname, and machine-specific packages.
{ pkgs, self, ... }:
let
  username = "valentinmouret";
in
{
  # All hosts are Apple Silicon.
  nixpkgs.hostPlatform = "aarch64-darwin";

  system.primaryUser = username;
  users.users.${username}.home = "/Users/${username}";

  # Set Git commit hash for darwin-version.
  system.configurationRevision = self.rev or self.dirtyRev or null;

  # Used for backwards compatibility, please read the changelog before changing.
  # $ darwin-rebuild changelog
  system.stateVersion = 4;

  system.defaults.".GlobalPreferences"."com.apple.mouse.scaling" = 10.0;
  system.defaults.NSGlobalDomain.AppleInterfaceStyleSwitchesAutomatically = true;
  system.defaults.NSGlobalDomain.NSAutomaticCapitalizationEnabled = false;
  system.defaults.NSGlobalDomain.NSAutomaticSpellingCorrectionEnabled = false;
  system.defaults.NSGlobalDomain."com.apple.mouse.tapBehavior" = 1;
  system.defaults.NSGlobalDomain."com.apple.trackpad.scaling" = 100.0;

  system.defaults.dock.autohide = true;
  system.defaults.trackpad.Clicking = true;
  system.keyboard.enableKeyMapping = true;
  system.keyboard.remapCapsLockToControl = true;

  fonts.packages = [ pkgs.nerd-fonts.jetbrains-mono ];

  # fzf is owned by the system layer because the fzf key bindings sourced from
  # /etc/zshrc (programs.zsh.enableFzf*) need the binary.
  environment.systemPackages = [ pkgs.fzf ];

  # Create /etc/zshrc that loads the nix-darwin environment.
  programs.zsh = {
    enable = true; # default shell on catalina
    # Completion and compinit are owned by Home Manager; leaving this on would
    # run compinit twice (once in /etc/zshrc, once in ~/.zshrc).
    enableCompletion = false;
    enableFzfCompletion = true;
    enableFzfGit = true;
    enableFzfHistory = true;
    enableSyntaxHighlighting = true;
  };

  networking.knownNetworkServices = [ "Wi-Fi" ];

  homebrew = {
    enable = true;
    onActivation = {
      autoUpdate = false;
      upgrade = false;
    };
    # macOS GUI apps installed on every host. `tailscale-app` is the only
    # Tailscale daemon: enabling `services.tailscale` as well would run a
    # second tailscaled fighting over /var/run/tailscaled.socket.
    casks = [
      "claude"
      "cyberduck"
      "discord"
      "ghostty"
      "google-chrome"
      "hey-desktop"
      "linear"
      "notion"
      "orbstack"
      "postico"
      "signal"
      "slack"
      "tailscale-app"
      "whatsapp"
    ];
  };
}

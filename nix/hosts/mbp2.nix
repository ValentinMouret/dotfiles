# `Valentins-MacBook-Pro-2` (work laptop, Determinate Nix).
{ pkgs, ... }:
{
  imports = [ ../modules/nix-determinate.nix ];

  nixpkgs.config.allowUnfree = true;

  # Work around nix-darwin's manual builder still using removed
  # nixos-render-docs flags with the current nixpkgs input.
  documentation.enable = false;
  system.tools.darwin-uninstaller.enable = false;

  # Pin the name darwin-rebuild uses to pick the configuration; macOS bumps it
  # (-2, -3) on Bonjour name conflicts.
  networking.localHostName = "Valentins-MacBook-Pro-2";
  networking.dns = [
    "1.1.1.1"
    "8.8.8.8"
  ];

  environment.systemPackages = with pkgs; [
    antigravity-cli
    babashka
    bat
    clojure
    clojure-lsp
    cmake
    devenv
    dockerfile-language-server
    eza
    fd
    fzf
    gh
    graphql-language-service-cli
    helix
    ispell
    localtunnel
    multimarkdown
    nil # Nix LSP
    nixfmt
    nodejs
    pnpm
    prettier
    python3
    rage
    ripgrep
    shellcheck
    shfmt
    tree-sitter
    tree-sitter-grammars.tree-sitter-clojure
    tree-sitter-grammars.tree-sitter-go
    tree-sitter-grammars.tree-sitter-python
    tree-sitter-grammars.tree-sitter-tsx
    tree-sitter-grammars.tree-sitter-typescript
    ty # Python LSP
    typescript
    typescript-language-server
    uv
    vscode-langservers-extracted
  ];

  environment.shellAliases = {
    emacs = "open -a Emacs";

    "spotlight::reindex" = "sudo mdutil -E /";
    "spotlight::status" = "mdutil -s /";

    "dns::flush" = "sudo dscacheutil -flushcache; sudo killall -HUP mDNSResponder";

    ls = "eza";
    ll = "ls -l";
    grep = "rg";
    cat = "bat";

    gs = "git status";
    ga = "git add";
    gc = "git commit";
    gd = "git diff";
    gl = "git log";
    gp = "git push";

    brew = "/opt/homebrew/bin/brew";
    "brew::update" = "/opt/homebrew/bin/brew update";
    "brew::upgrade" =
      "/opt/homebrew/bin/brew update && /opt/homebrew/bin/brew upgrade && /opt/homebrew/bin/brew upgrade --cask";
    "brew::cleanup" = "/opt/homebrew/bin/brew cleanup";

    codex-work = ''CODEX_HOME="$HOME/.codex-work" codex'';
  };

  environment.variables = {
    EDITOR = "hx";
  };

  environment.pathsToLink = [ "/share/zsh" ];

  # char-stt (local speech-to-text server) resolves through /etc/hosts.
  system.activationScripts.charSttHostAlias.text = ''
    hostsFile=/etc/hosts
    line='127.0.0.1 char-stt.local'

    grep -Fqx "$line" "$hostsFile" || printf '\n%s\n' "$line" >> "$hostsFile"
  '';

  homebrew = {
    onActivation = {
      cleanup = "uninstall";
      extraFlags = [ "--force-cleanup" ];
    };
    taps = [
      {
        name = "kaeden/tap";
        clone_target = "https://tangled.org/kaeden.codes/homebrew-tap";
      }
      "steipete/tap"
      "anomalyco/tap"
    ];
    brews = [
      {
        name = "postgresql@18";
        restart_service = true;
        link = true;
      }
      "libvterm"
      "opencode"
      "rtk"
      "sox"
      "zml/zml/llmd"
    ];
    casks = [
      "anomalyco/tap/hex"
      "chatgpt"
      "kaeden/tap/airband"
      "lm-studio"
      "middleclick"
      "obsidian"
      "steipete/tap/trimmy"
      "zed"
    ];
  };
}

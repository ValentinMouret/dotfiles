{ pkgs, ... }:
{
  # Core user CLI packages. Project-specific toolchains (Rust, Java, Clojure,
  # language servers) belong in per-project flake devShells via direnv.
  home.packages = with pkgs; [
    bat
    eza
    fd
    fzf
    gh
    helix
    jujutsu
    multimarkdown
    nil # Nix LSP
    nixfmt
    nodejs
    pi-coding-agent # pi agent harness, https://pi.dev
    pnpm
    prettier
    ripgrep
    typescript
  ];
  home.shellAliases = {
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
  };
  home.sessionVariables = {
    LANG = "en_GB.UTF-8";
    LC_ALL = "en_GB.UTF-8";
    EDITOR = "hx";
    BAT_THEME = "Nord";
    FZF_DEFAULT_COMMAND = ''fd --type f --hidden --exclude .git'';
    NODE_PATH = "$HOME/.npm-packages/lib/node_modules";
  };
}

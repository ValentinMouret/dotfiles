# Core user CLI packages for `Valentins-MacBook-Pro`.
#
# Project-specific toolchains (Rust, Java, Clojure, language servers) belong in
# per-project flake devShells via direnv. `Valentins-MacBook-Pro-2` installs
# the same tools (plus more) from its system profile instead, so this list is
# not shared.
{ pkgs, ... }:
{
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

  home.packages = with pkgs; [
    bat
    eza
    fd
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
}

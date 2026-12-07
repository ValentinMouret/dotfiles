# Home Manager for `Valentins-MacBook-Pro` (M1 MBP, codex machine).
{ pkgs, ... }:
let
  # Standard cached Emacs avoids the failing libgccjit/native-compilation build
  # on this macOS release. Revisit with a tested toolchain update.
  my-emacs = pkgs.emacs;
  my-emacs-with-packages = (pkgs.emacsPackagesFor my-emacs).emacsWithPackages (
    epkgs: with epkgs; [
      pkgs.mu
      vterm
      multi-vterm
      pdf-tools
      treesit-grammars.with-all-grammars
    ]
  );
in
{
  imports = [
    ./common.nix
    ./cli.nix
  ];

  # Nix profiles come before /opt/homebrew/bin so Nix packages win over
  # Homebrew formulae.
  home.sessionPath = [
    "$HOME/.npm-packages/bin"
    "/etc/profiles/per-user/$USER/bin"
    "/run/current-system/sw/bin"
    "/opt/homebrew/bin"
    "$HOME/.local/bin"
  ];

  home.packages = with pkgs; [
    emacs-all-the-icons-fonts
    mu
  ];

  programs.zsh.initContent = ''
    function github::clone_repo {
      local input="$1"
      input="''${input#https://github.com/}"
      input="''${input#git@github.com:}"
      input="''${input%.git}"
      if [[ "$input" != */* ]]; then
        echo "Usage: github::clone_repo <owner/repo | github-url>" >&2
        return 1
      fi
      git clone "git@github.com:$input.git" "$HOME/Developer/$input"
    }
  '';

  programs = {
    emacs = {
      enable = true;
      package = my-emacs-with-packages;
    };

    difftastic = {
      enable = true;
      git.enable = true;
    };
  };
}

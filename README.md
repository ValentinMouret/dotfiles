# Dotfiles

Single source of truth for macOS configuration:

- **Nix** (`nix/`): multi-host nix-darwin + Home Manager configuration (`Valentins-MacBook-Pro` and `Valentins-MacBook-Pro-2`).
- **Emacs** (`.emacs.d/`): the full editor configuration, symlinked to `~/.emacs.d`.

Shell, Helix, Git, and package setup are declared in Nix; the legacy zsh/fish/Brewfile bootstrap scripts were removed.

## Bootstrap

Install Nix with the Determinate Systems installer:

```sh
curl --proto '=https' --tlsv1.2 -sSf -L https://install.determinate.systems/nix | sh -s -- install
```

## Apply Nix

From the repository root (substitute `Valentins-MacBook-Pro` or `Valentins-MacBook-Pro-2`):

```sh
sudo darwin-rebuild switch --flake ./nix#Valentins-MacBook-Pro-2
```

To check a change before applying it:

```sh
nix flake check ./nix
nix build --no-write-lock-file ./nix#darwinConfigurations.Valentins-MacBook-Pro-2.system
```

`nix/README.md` documents the module layout, per-host differences, ownership boundaries, and GC policy.

## Emacs

`.emacs.d/` is symlinked to `~/.emacs.d`. On `Valentins-MacBook-Pro`, the Emacs binary and native packages (`mu4e`, `vterm`, `pdf-tools`, tree-sitter grammars) are provided by Home Manager in `nix/home/m1-codex.nix`.

`.emacs.d/AGENTS.md` covers conventions, the Java LSP setup, and performance debugging.

## Layout

```
nix/          nix-darwin + Home Manager configuration
.emacs.d/     Emacs configuration
```

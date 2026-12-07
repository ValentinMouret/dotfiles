# Valentin's macOS configuration

Authoritative Nix configuration for macOS (nix-darwin + Home Manager). Mirrored under `nix/` in `valentinmouret/dotfiles`.

- `flake.nix`: pinned inputs, Darwin/Home Manager integration.
- `hosts/m1-codex.nix`: M1 MBP platform and primary user (`Valentins-MacBook-Pro`).
- `modules/darwin.nix`: system defaults, fonts, Nix + weekly GC, Homebrew GUI app manifest.
- `home/cli.nix`: core user CLI packages, aliases, and session variables.
- `home.nix`: Emacs, Git + difftastic, direnv, zsh, nushell, starship.
- `home/helix.toml`: Helix configuration.

Keep `flake.lock` committed. Do not bump `stateVersion` just to update packages.

## Build and apply

```sh
# Dry build first:
nix build --no-write-lock-file .#darwinConfigurations.Valentins-MacBook-Pro.system

# Apply:
sudo darwin-rebuild switch --flake .#Valentins-MacBook-Pro
```

## Ownership boundaries

- **Home Manager**: core user CLIs, shell, Git (`difftastic`), Helix, Emacs (`mu4e`, `vterm`, `pdf-tools`, tree-sitter), `direnv` / `nix-direnv`.
- **Per-project devShells**: project-specific toolchains and language servers (Rust, Java, Clojure, Terraform, etc.).
- **Homebrew** (declared in `modules/darwin.nix`): macOS GUI apps (including `tailscale-app`) and `postgresql@14`. `autoUpdate`, `upgrade`, and `cleanup` are off during activation. `reMarkable.app` is installed outside Homebrew.
- **Fast-moving agent CLIs**: `claude` / `codex` in `~/.npm-packages`, `hey` in `~/.local/bin`, `antigravity-cli` via Homebrew cask, `pi-coding-agent` via Nix.
- **Garbage collection**: `nix.gc` runs weekly (Sunday 03:15) pruning generations older than 14 days, alongside `nix.optimise.automatic = true`.

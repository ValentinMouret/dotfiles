# Valentin's macOS configuration

Authoritative Nix configuration for two Apple Silicon Macs (nix-darwin + Home Manager).

| Host | Machine | Nix daemon |
| --- | --- | --- |
| `Valentins-MacBook-Pro` | M1 MBP, codex machine | nix-darwin (`nix.gc`, `nix.optimise`) |
| `Valentins-MacBook-Pro-2` | work laptop | Determinate Nix (`nix.enable = false` + launchd GC/optimise) |

## Layout

- `flake.nix`: pinned inputs, the `mkHost` helper, both `darwinConfigurations`, `formatter`, `checks.wt-syntax`.
- `modules/darwin.nix`: everything both hosts share — macOS defaults, fonts, `fzf`, zsh fzf bindings, `fzf` in the system profile, the shared Homebrew cask set, `stateVersion`.
- `modules/nix-determinate.nix`: the `nix.enable = false` + `launchd.daemons.nix-gc` / `nix-optimise` model.
- `hosts/m1-codex.nix`: M1-only — native Nix GC/optimise, `iosevka` + `jetbrains-mono`, Homebrew `postgresql@14` and casks, DNS.
- `hosts/mbp2.nix`: work-laptop-only — Determinate Nix import, `allowUnfree`, hostname, `documentation` / `darwin-uninstaller` workarounds, system packages, aliases, `/etc/hosts` alias, Homebrew taps/brews (`postgresql@18`)/casks, `cleanup = "uninstall"`.
- `home/common.nix`: shared Home Manager — `wt`, `_wt` completion, session variables, zsh, Git identity, starship, direnv, Helix.
- `home/cli.nix`: M1-only core CLI packages and short Git aliases. The work laptop installs the same tools (plus more) from its system profile instead.
- `home/m1-codex.nix`: Emacs (`mu4e`, `vterm`, `pdf-tools`, tree-sitter), difftastic, M1 PATH order.
- `home/mbp2.nix`: SSH-signing Git, delta, `jdk25`, nushell, `OLLAMA_*` / `SSH_AUTH_SOCK`, `wtcd`, FZF bindings.
- `scripts/wt`, `scripts/_wt`: worktree helper and its zsh completion.
- `home/helix.toml`, `home/helix-languages.toml`: Helix configuration, wired through `xdg.configFile`.

Keep `flake.lock` committed. Do not bump `stateVersion` just to update packages.

## Build and apply

From `nix/`:

```sh
# Dry build first:
nix build --no-write-lock-file .#darwinConfigurations.Valentins-MacBook-Pro.system
nix build --no-write-lock-file .#darwinConfigurations.Valentins-MacBook-Pro-2.system

# Apply:
sudo darwin-rebuild switch --flake .#Valentins-MacBook-Pro
sudo darwin-rebuild switch --flake .#Valentins-MacBook-Pro-2
```

`drs` on the work laptop points at this flake. Retire `~/.config/nix-darwin` once that host has switched.

## Secrets

No secret belongs in this repository. Machine-local secrets (API keys, tokens) live outside Nix — `direnv`, the keychain, or Secretive.

## Ownership boundaries

- **Home Manager**: core user CLIs, shell, Git, Helix, Emacs, `direnv` / `nix-direnv`, `wt`. Owns zsh completion (`compinit`), so `modules/darwin.nix` sets `programs.zsh.enableCompletion = false` to keep `/etc/zshrc` from running `compinit` a second time.
- **System layer** (`modules/darwin.nix`): `fzf`, because the fzf key bindings sourced from `/etc/zshrc` need the binary.
- **Per-project devShells**: project-specific toolchains and language servers (Rust, Java, Clojure, Terraform, etc.).
- **Homebrew**: macOS GUI apps in `modules/darwin.nix`, plus per-host brews and casks. `autoUpdate` and `upgrade` are off during activation; cleanup is `none` on the M1 and `uninstall` on the work laptop.
- **Tailscale**: the `tailscale-app` cask is the only daemon. Do not also enable `services.tailscale` — a second `tailscaled` fights the app over `/var/run/tailscaled.socket`. The CLI comes from the cask (`/usr/local/bin/tailscale`).
- **Fast-moving agent CLIs**: `claude` / `codex` in `~/.npm-packages`, `hey` in `~/.local/bin`, `antigravity-cli` via Homebrew cask, `pi-coding-agent` via Nix.
- **Garbage collection**: `Valentins-MacBook-Pro` uses `nix.gc` (weekly, Sunday 03:15, older than 14 days) plus `nix.optimise.automatic`. `Valentins-MacBook-Pro-2` uses `launchd.daemons.nix-gc` / `nix-optimise` (Sunday 03:15 / 04:15, older than 30 days).

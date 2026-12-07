# Home Manager configuration shared by every host.
#
# Host files (`home/*.nix`) add only what is machine-specific: editors and
# toolchains, Git signing backend, PATH order, and machine-local variables.
{ pkgs, ... }:
let
  username = "valentinmouret";
in
{
  home.username = username;

  # This value determines the Home Manager release that your
  # configuration is compatible with. This helps avoid breakage
  # when a new Home Manager release introduces backwards
  # incompatible changes.
  #
  # You can update Home Manager without changing this value. See
  # the Home Manager release notes for a list of state version
  # changes in each release.
  home.stateVersion = "23.11";

  xdg.configFile = {
    "helix/config.toml".source = ./helix.toml;
    "helix/languages.toml".source = ./helix-languages.toml;
  };

  home.packages = with pkgs; [
    (writeShellApplication {
      name = "wt";
      runtimeInputs = [
        bash
        coreutils
        direnv
        fzf
        gawk
        git
        gnugrep
        gnused
        nodejs
        pnpm
        bun
      ];
      text = builtins.readFile ../scripts/wt;
    })
    (aspellWithDicts (d: [
      d.en
      d.sv
    ]))
  ];

  # `_wt` lands in a private directory, so the fpath entry must be added before
  # Home Manager runs compinit (mkOrder 570).
  home.file.".local/share/zsh/completions/_wt".source = ../scripts/_wt;

  home.sessionVariables = {
    LANG = "en_GB.UTF-8";
    LC_ALL = "en_GB.UTF-8";
    EDITOR = "hx";
    BAT_THEME = "Nord";
    NODE_PATH = "$HOME/.npm-packages/lib/node_modules";
  };

  programs = {
    home-manager.enable = true;

    direnv = {
      enable = true;
      nix-direnv.enable = true;
      enableZshIntegration = true;
    };

    zsh = {
      enable = true;
      enableCompletion = true;
      history = {
        path = "$HOME/.zsh_history";
        ignoreSpace = true;
        ignoreAllDups = true;
      };
      profileExtra = ''
        source "$HOME/.orbstack/shell/init.zsh" 2>/dev/null || :
      '';
      initContent = pkgs.lib.mkOrder 550 ''
        fpath+=("$HOME/.local/share/zsh/completions")
      '';
    };

    git = {
      enable = true;
      settings = {
        user = {
          name = "Valentin Mouret";
          email = "valentin.mouret@hey.com";
        };
        init = {
          defaultBranch = "main";
        };
        github = {
          user = "ValentinMouret";
        };
        diff = {
          colorMoved = "default";
        };
        merge = {
          conflictstyle = "diff3";
        };
        pull = {
          rebase = true;
        };
        push = {
          autoSetupRemote = true;
        };
        rerere = {
          enabled = true;
        };
      };
    };

    starship = {
      enable = true;
      settings = {
        add_newline = false;
        character = {
          success_symbol = "[➜](bold green)";
          error_symbol = "[➜](bold red)";
        };
      };
    };
  };
}

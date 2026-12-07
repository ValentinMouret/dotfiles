{ pkgs, ... }:

let
  # Standard cached Emacs avoids the failing libgccjit/native-compilation build
  # on this macOS release. Revisit with a tested toolchain update.
  my-emacs = pkgs.emacs;
  my-emacs-with-packages = (pkgs.emacsPackagesFor my-emacs).emacsWithPackages (epkgs: with epkgs; [
    pkgs.mu
    vterm
    multi-vterm
    pdf-tools
    treesit-grammars.with-all-grammars
  ]);
in
{
  # Home Manager needs a bit of information about you and the
  # paths it should manage.
  imports = [ ./home/cli.nix ];

  xdg.configFile."helix/config.toml".source = ./home/helix.toml;

  home.username = "valentinmouret";
  # home.homeDirectory = "/Users/valentinmouret";

  # This value determines the Home Manager release that your
  # configuration is compatible with. This helps avoid breakage
  # when a new Home Manager release introduces backwards
  # incompatible changes.
  #
  # You can update Home Manager without changing this value. See
  # the Home Manager release notes for a list of state version
  # changes in each release.
  home.stateVersion = "23.11";

  home.packages = with pkgs; [
    emacs-all-the-icons-fonts
    (aspellWithDicts (d: [ d.en d.sv ]))
    mu
  ];

  # Let Home Manager install and manage itself.
  programs = {
    emacs = {
      enable = true;
      package = my-emacs-with-packages;
    };
    home-manager.enable = true;

    direnv = {
      enable = true;
      nix-direnv.enable = true;
      enableZshIntegration = true;
    };

    difftastic = {
      enable = true;
      git.enable = true;
    };

    zsh = {
      enable = true;
      enableCompletion = true;
      history = {
        ignoreAllDups = true;
      };
      envExtra = ''
        # Prefer declared Nix profiles over bootstrap/system paths in non-login shells.
        path=(/etc/profiles/per-user/$USER/bin /run/current-system/sw/bin $path)
        typeset -U path
      '';
      profileExtra = ''
        path=(
          "$HOME/.npm-packages/bin"
          /etc/profiles/per-user/$USER/bin
          /run/current-system/sw/bin
          /opt/homebrew/bin
          $path
          "$HOME/.local/bin"
        )
        typeset -U path
        source "$HOME/.orbstack/shell/init.zsh" 2>/dev/null || :
      '';
      initContent = ''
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
    };

    nushell = {
      enable = true;
    };

    git = {
      enable = true;

      settings = {
        user = {
          name = "Valentin Mouret";
          email = "valentin.mouret@hey.com";
        };
        init = { defaultBranch = "main"; };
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

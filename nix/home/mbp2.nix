# Home Manager for `Valentins-MacBook-Pro-2` (work laptop).
{ pkgs, ... }:
{
  imports = [ ./common.nix ];

  home.sessionPath = [
    "$HOME/.local/bin"
    "$HOME/.npm-packages/bin"
    "$HOME/go/bin"
  ];

  home.sessionVariables = {
    OLLAMA_API_BASE = "http://127.0.0.1:11434";
    OLLAMA_CONTEXT_LENGTH = "65536";
    SSH_AUTH_SOCK = "/Users/valentinmouret/Library/Containers/com.maxgoedjen.Secretive.SecretAgent/Data/socket.ssh";
  };

  home.shellAliases = {
    cc = "claude --permission-mode auto";
    codex = "codex --dangerously-bypass-approvals-and-sandbox";
    oc = "opencode";
    gfp = "git fetch -p && git pull";
    gbp = "git branch -vv | grep ': gone]' | awk '{print $1}' | xargs git branch -D";
    ssh = "ghostty +ssh --";
    drs = "sudo darwin-rebuild switch --flake ~/Developer/valentinmouret/dotfiles/nix#Valentins-MacBook-Pro-2";
  };

  home.packages = with pkgs; [
    ghostscript
    poppler
    texliveTeTeX
    wordnet
  ];

  programs = {
    man.enable = true;
    # Secretive holds the signing key; signing goes through ssh-keygen.
    git.signing = {
      key = "/Users/valentinmouret/.ssh/github.pub";
      format = "ssh";
    };
    git.settings = {
      commit.gpgsign = true;
      gpg.ssh.program = "/usr/bin/ssh-keygen";
    };

    delta = {
      enable = true;
      enableGitIntegration = true;
      options = {
        navigate = true;
        light = false;
        side-by-side = true;
        line-numbers = true;
      };
    };

    java = {
      enable = true;
      package = pkgs.jdk25;
    };

    nushell = {
      enable = true;
      loadSessionVariables = false;
    };
  };

  programs.zsh.profileExtra = ''
    eval "$(/opt/homebrew/bin/brew shellenv)" 2>/dev/null || :
  '';

  programs.zsh.initContent = ''
    # Accepts https://github.com/owner/repo, git@github.com:owner/repo, or owner/repo.
    github::clone_repo() {
      local dev_path="$1"
      dev_path="''${dev_path#https://github.com/}"
      dev_path="''${dev_path#git@github.com:}"
      dev_path="''${dev_path%/}"
      dev_path="''${dev_path%.git}"
      [[ "$dev_path" == ?*/?* && "$dev_path" != */*/* ]] || {
        echo "Unknown GitHub format: $1" >&2
        return 1
      }
      mkdir -p "$(dirname "$HOME/Developer/$dev_path")"
      git clone "git@github.com:$dev_path" "$HOME/Developer/$dev_path"
    }

    export FZF_DEFAULT_COMMAND='fd --type f --hidden --follow --exclude .git'
    export FZF_CTRL_T_COMMAND="$FZF_DEFAULT_COMMAND"
    export FZF_ALT_C_COMMAND='fd --type d --hidden --follow --exclude .git'
    export FZF_CTRL_R_OPTS="
      --preview 'echo {}'
      --preview-window up:3:hidden:wrap
      --bind 'ctrl-/:toggle-preview'
      --bind 'ctrl-y:execute-silent(echo -n {2..} | pbcopy)+abort'
      --color header:italic
      --header 'Press CTRL-Y to copy command into clipboard'
      --scheme=history"

    WORDCHARS='*?_-.[]~=&;!#$%^(){}<>'

    wtcd() {
      local dir
      dir="$(wt cd)"
      [[ -n "$dir" ]] && cd "$dir"
    }

    launchctl setenv OLLAMA_CONTEXT_LENGTH "$OLLAMA_CONTEXT_LENGTH"
  '';
}

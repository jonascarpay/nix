{ pkgs, unstable, inputs, ... }:
let

  python = {
    home.packages = [
      pkgs.ty
      (pkgs.python3.withPackages (p: [
        p.polars
        p.matplotlib
        p.seaborn
        p.ipython
        p.jupyterlab
        p.beautifulsoup4
        p.altair
        p.requests
      ]))
    ];
    programs.ruff = {
      enable = true;
      settings = {
        line-length = 120;
        per-file-ignores = {
          "__init__.py" = [ "F401" ];
        };
        lint = {
          select = [ "ALL" ];
          ignore = [
            "T" # https://docs.astral.sh/ruff/rules/#flake8-print-t20
            "S603" # https://docs.astral.sh/ruff/rules/subprocess-without-shell-equals-true/
            "S607" # https://docs.astral.sh/ruff/rules/start-process-with-partial-path/
            "INP001" # https://docs.astral.sh/ruff/rules/implicit-namespace-package/
            "D" # https://docs.astral.sh/ruff/rules/#pydocstyle-d
            "EM102"
            "TRY003"
          ];
        };
      };
    };
  };

  rust = {
    home.packages = [
      pkgs.cargo
      pkgs.rustc
      pkgs.rust-analyzer
      pkgs.rustfmt
      pkgs.clippy
      pkgs.clang
    ];
  };

  claude = {
    home.packages = [
      unstable.claude-code
    ];
    programs.git.ignores = [ ".claude" ];
  };

  yazi = {
    programs.yazi = {
      enable = true;
      shellWrapperName = "y";
    };
    programs.fish.shellAbbrs.rn = "yazi";
  };

in
{
  imports = [
    ./direnv.nix
    ./fish.nix
    ./tmux.nix
    ./vim
    ./git.nix
    ./jujutsu.nix
    ./postgres.nix
    ./daily.nix
    inputs.agenix.homeManagerModules.age
    python
    rust
    claude
    yazi
    ./starship.nix
  ];

  programs.bat.enable = true;

  manual.manpages.enable = true;

  xdg.enable = true;

  # programs.powerline-go = {
  #   enable = true;
  #   modules = [ "venv" "host" "ssh" "cwd" "perms" "git" "exit" "nix-shell" "jobs" ];
  #   settings = {
  #     hostname-only-if-ssh = true;
  #     cwd-max-depth = 4;
  #     max-width = 80;
  #   };
  #   pathAliases = {
  #     "\\~/Dev" = "Dev";
  #     "/nix/store" = "nst";
  #   };
  # };

  home = {
    stateVersion = "23.05";
    packages = [
      pkgs.silver-searcher-ng # TODO do I use this? yes for fzf fg
      pkgs.visidata
      pkgs.cloc
      pkgs.entr
      pkgs.jq
      pkgs.tldr
      pkgs.ripgrep
      pkgs.zip
    ];

    sessionVariables = {
      EDITOR = "nvim";
      PAGER = "less";
    };

  };

  programs.fzf.enable = true;

  programs.eza = {
    enable = true;
    git = true;
    icons = "auto";
  };

  programs.fd = {
    enable = true;
    ignores = [ ".git/*" ];
  };

  programs.ssh = {
    enable = true;
    enableDefaultConfig = false; # old HM defaults were all equivalent to OpenSSH defaults
  };

}

{
  config,
  pkgs,
  pkgsUnstable,
  nixpkgs,
  nixpkgsUnstable,
  doomemacs,
  nu-scripts,
  username,
  jj-hunk,
  ...
}@args:
let
  inherit (pkgs) lib stdenv;
  inherit (stdenv.hostPlatform) system;
  guiEnabled = args.guiEnabled or stdenv.hostPlatform.isDarwin;

  carapacePatched = pkgsUnstable.carapace.overrideAttrs (old: {
    version = "1.5.7";
    src = pkgs.fetchFromGitHub {
      owner = "dwb";
      repo = "carapace-bin";
      rev = "5f6412369aad905e87731f956c844f75453ee783";
      hash = "sha256-qxekB9UzJ2ncK4oElm7Ihup3179Vo/AD9IDDdH3nAfw=";
    };
    proxyVendor = true;
    vendorHash = "sha256-ABppEG8uIXKbEq51hlUVbCsmt1cAgJex4S25fBb37os=";
  });

  # nushellLocal = pkgsUnstable.nushell.overrideAttrs (old: {
  #   patches = [ ./nushell-crossterm-fix.patch ];
  #   doCheck = false;
  #   cargoDeps = old.cargoDeps.overrideAttrs (lib.const {
  #     inherit (old) src;
  #     patches = [ ./nushell-crossterm-fix.patch ];
  #     name = "${old.pname}-vendor";
  #     hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
  #   });
  # });

  userName = "Dani Brown";
  userEmail = "d@dani.cool";

  difftAutoDisplay = pkgs.writeShellApplication {
    name = "difft-auto-display";
    runtimeInputs = [ pkgsUnstable.difftastic ];
    text = ''
      display=inline
      width=$(tput cols)

      args=("$@")
      for ((i=0; i<''${#args[@]} ; i++)); do
          if [[ "''${args[i]}" == "--width" ]]; then
              width="''${args[i+1]}"
              break
          fi
      done

      if (( width >= 156 )); then
        display=side-by-side
      fi

      exec difft --display "$display" "$@"
    '';
  };

  prebuiltPkg = (
    name:
    stdenv.mkDerivation {
      inherit name;
      src = ./prebuilt/${name}.tar.xz;
      dontConfigure = true;
      dontBuild = true;
      doCheck = false;
      dontFixup = true;
      installPhase = ''
        mkdir "$out"
        mv * "$out/"
      '';
    }
  );
in
{
  imports = [
    (
      { ... }@args:
      {
        config._module.args = {
          inherit guiEnabled;
        };
      }
    )
    ./channel-pins.nix
    ./registry-pins.nix
    ./emacs.nix
    ./nushell-vterm
    ./linkapps.nix
    ./claude.nix
  ];

  home.stateVersion = "23.11"; # XXX: remember, don't change!

  home.username = username;
  home.homeDirectory =
    if stdenv.hostPlatform.isDarwin then "/Users/${username}" else "/home/${username}";

  home.language.base = "en_GB.UTF-8";

  home.sessionPath = [
    "$HOME/.local/bin" # uv at least puts stuff in here
  ];

  xdg.enable = true; # don't use macos dirs for stuff

  home.packages =
    [
      jj-hunk.packages.${system}.default
    ]
    ++ (with pkgs; [
      aws-vault
      fd
      gh
      git-absorb
      git-extras
      graphviz
      home-manager
      htop
      (prebuiltPkg "iosevkaDWB")
      (prebuiltPkg "iosevkaDWBTerm")
      jc # makes JSON out of standard commands, used in my nushell utils
      mosh
      nixd
      nixfmt
      # nodejs_22 # mainly for emacs copilot but generally useful too ig
      plantuml
      python3
      (python3Packages.callPackage ./pkgs/rassumfrassum.nix { })
      ripgrep
      rsync
      (ruby_3_4.withPackages (
        ps: with ps; [
          faraday
          nokogiri
          pry
        ]
      ))
      uv
      watchman # for jj status
      wget
      zstd

      (writeShellApplication {
        name = "jj-fix-util-piper";
        text = builtins.readFile ./bin/jj-fix-util-piper;
      })
      (writeShellApplication {
        name = "pemacs";
        text = builtins.readFile ./bin/pemacs;
      })
    ])
    ++ (with pkgsUnstable; [
      awscli2
      delve
      difftastic
      go
      gopls
      (symlinkJoin {
        name = "gotools";
        paths = [ gotools ];
        # bundle clashes with ruby bundler!
        # modernize is also provided by gopls!
        postBuild = ''
          mv $out/bin/bundle $out/bin/gobundle
          if [[ -f $out/bin/modernize ]]; then rm $out/bin/modernize; fi
        '';
      })
      jjui
      sandbox-runtime
      tailcat
    ])
    ++ lib.optionals stdenv.hostPlatform.isDarwin (
      (with pkgs; [
        reattach-to-user-namespace
      ])
      ++ (with pkgsUnstable; [
        container # https://github.com/apple/container
      ])
    );

  fonts.fontconfig.enable = true;

  home.file.nushell-my-scripts = {
    source = ./conf/nushell;
    target = ".config/nushell/scripts/my";
  };

  home.file.nushell-contrib-custom-completions-scripts = {
    source = "${nu-scripts}/custom-completions";
    target = ".config/nushell/scripts/contrib/custom-completions";
  };

  home.file.nushell-contrib-nu-hooks-scripts = {
    source = "${nu-scripts}/nu-hooks";
    target = ".config/nushell/scripts/contrib/nu-hooks";
  };

  home.file.editrc = {
    target = ".editrc";
    text = ''
      bind -v
    '';
  };

  # this is great but how to merge it with the one already there?
  # home.file.".npmrc" = {
  #   text = ''
  #     ignore-scripts=true
  #     min-release-age=7
  #     save-exact=true
  #     engine-strict=true
  #   '';
  # };
  # home.file.".yarnrc.yml" = {
  #   text = ''
  #       npmMinimalAgeGate: 10080
  #   ''
  # }

  xdg.configFile."pnpm/rc" = {
    text = ''
        minimum-release-age=10080
    '';
  };

  xdg.configFile."uv/uv.toml" = {
    text = ''
        exclude-newer = "7 days"
    '';
  };

  home.file.".config/ghostty/config" = {
    text = ''
      font-family = "Iosevka DWB Term"
      font-size = 12
      window-theme = dark
      theme = light:GitHub,dark:GitHub Dark
      auto-update = off

      keybind = ctrl+[=text:\x1b
    '';
  };

  home.file.haskeline = {
    target = ".haskeline";
    text = ''
      editMode: Vi
    '';
  };

  home.file.psqlrc = {
    target = ".psqlrc";
    text = ''
      \pset linestyle unicode
      \pset border 2
      \pset null ␀
      \set PROMPT1 '%[%033[33;1m%]%x%[%033[0m%]%[%033[1m%]%/%[%033[0m%]%R%# '
      \timing
      \x auto
    '';
  };

  home.file.".rgignore" = {
    text = ''
      .jj/
    '';
  };

  home.file.".local/share/my-ollama-models" = {
    source = ./conf/ollama-models;
  };

  xdg.configFile."fd/ignore" = {
    text = ''
      .jj/
    '';
  };

  home.shellAliases = {
    g = "git";
    ll = "ls -l";
    la = "ls -la";
  };

  programs.carapace = {
    enable = true;
    # package = carapacePatched;
  };

  programs.direnv = {
    enable = true;
    package = pkgs.direnv.overrideAttrs { doCheck = false; };
    enableNushellIntegration = true;
    enableFishIntegration = false;
    nix-direnv.enable = true;
  };

  programs.git = {
    enable = true;
    ## XXX: not this because it uses openssh from nixpkgs, which
    ## doesn't include keychain integration.
    # package = pkgs.gitAndTools.gitFull;

    package =
      let
        unwrappedGit = pkgsUnstable.git;
        gitJjGuard = pkgs.writeShellScript "git-jj-guard" ''
          set -eu
          dir=$PWD
          jj_root=
          while [ "$dir" != / ]; do
            if [ -d "$dir/.jj" ]; then
              jj_root=$dir
              break
            fi
            dir=$(dirname "$dir")
          done
          if [ -n "$jj_root" ]; then
            if [ "''${1:-}" = --unsafe-force-in-jj-repo ]; then
              shift
            elif [ -n "''${gitforceinjj:-}" ]; then
              :
            elif [ -n "''${CLAUDECODE:-}" ] || [ -n "''${CODEX_SESSION_ID:-}" ]; then
              printf 'git: refused to run inside a Jujutsu (jj) repo (.jj/ found at %s).\n' "$jj_root" >&2
              printf 'git: if you are an agent, remember that you should be using Jujutsu and read the jj skill\n' >&2
              exit 1
            fi
          fi
          exec ${unwrappedGit}/bin/"$(basename "$0")" "$@"
        '';
      in
      pkgs.symlinkJoin {
        name = "git-jj-safe-${unwrappedGit.version}";
        paths = [ unwrappedGit ];
        postBuild = ''
          rm $out/bin/git
          install -m755 ${gitJjGuard} $out/bin/git
          ln -s ${unwrappedGit}/bin/git $out/bin/gitunsafe
        '';
      };

    ignores = [
      ".DS_Store"
      "*~"
      ".tmp/"
      ".dir-locals-2.el"
      ".direnv/"
    ];

    lfs.enable = true;

    settings = {
      user = {
        name = userName;
        email = userEmail;
      };
      alias = {
        a = "annex";
        aa = "add --all";
        ai = "add -i";
        ap = "add -p";
        ar = "add --update :/";
        ara = "add --all :/";
        as = "!\"f() { git ls-files -m | grep $1 | xargs git add; }; f\"";
        au = "add --update";
        br = "branch";
        branch-delete-merged = "!git branch --merged | grep -v '\\*' | xargs -n 1 git branch -d";
        brn = "rev-parse --abbrev-ref HEAD";
        changelog = "log --reverse '--format=* %s (%an)'";
        ci = "commit -v";
        cia = "commit -av";
        ciam = "commit -am";
        ciar = "!git ar && git ci";
        cim = "commit -m";
        cip = "commit -pv";
        co = "checkout";
        cob = "checkout -";
        com = "!git switch \"$(basename \"$(git rev-parse --abbrev-ref origin/HEAD)\")\"";
        commend = "commit --amend --no-edit";
        conflicts = "!git status --porcelain=2 | awk '$1 == \"u\" { print $11 }'";
        di = "diff";
        dic = "diff --cached";
        dim = "!set -e; upstream=$(git rev-parse --symbolic-full-name '@{upstream}'); git diff $(git merge-base --fork-point $upstream)..HEAD";
        fixauthor = "commit --amend --reset-author --no-edit";
        fixup = "!\"git commit --fixup $(git log --color=always --format='%C(auto)%h%d %s %C(black)%C(bold)%cr' | fzf --ansi --no-sort --reverse | awk '{print $1}')\"";
        graph = "log --graph --pretty=format':%C(yellow)%h%Cblue%d%Creset %s %C(white) %an, %ar%Creset'";
        grog = "log --graph --abbrev-commit --decorate --all --format=format:\\\"%C(bold blue)%h%C(reset) - %C(bold cyan)%aD%C(dim white) - %an%C(reset) %C(bold green)(%ar)%C(reset)%C(bold yellow)%d%C(reset)%n %C(white)%s%C(reset)\\\"";
        ignore = "update-index --assume-unchanged";
        ignored = "!git ls-files -v | awk '/^h /{print $2}'";
        l = "log --pretty=format:'%Cred%h%Creset -%C(yellow)%d%Creset %s %Cgreen(%cr) %C(bold blue)<%an>%Creset' --abbrev-commit";
        pb = "publish-branch";
        ph = "push";
        prr = "!git publish-branch --ignore-exists && hub browse -- \"compare/$(git rev-parse --abbrev-ref head)?expand=1\"";
        prune-squashed-branches = "!f() { set -e; git switch \"$1\"; git pull; git remote prune origin; git delete-squashed-branches --proceed; }; f \"$(basename \"$(git rev-parse --abbrev-ref origin/HEAD)\")\"";
        pu = "pull";
        pur = "pull --rebase";
        purph = "!git pull --rebase && git push";
        re = "rebase";
        root = "rev-parse --show-toplevel";
        sf = "status";
        sm = "submodule";
        squash = "rebase --autosquash";
        ss = "status -sb";
        st = "status -sb";
        sw = "switch";
        unignore = "update-index --no-assume-unchanged";
        unwip = "reset HEAD^";
        wip = "!git add --all :/ && git commit -n -m DANWIP";
      };
      core = {
        sparseCheckout = true;
        quotepath = false;
        pager = "less -XR";
        untrackedCache = true;
      };
      merge = {
        stat = true;
      };
      color.ui = "auto";
      diff = {
        mnemonicprefix = true;
        compactionHeuristic = true;
        colorMoved = "default";
      };
      push = {
        default = "current";
        autoSetupRemote = true;
      };
      status = {
        relativePaths = true;
        submoduleSummary = true;
      };
      credential =
        if stdenv.hostPlatform.isDarwin then
          { }
        else
          {
            helper = "osxkeychain";
          };
      branch.sort = "committerdate";
      github.user = "dwb";
      init.defaultBranch = "main";
      pull.ff = "only";
      rebase.autoSquash = true;
      rerere.enabled = true;

      # this is too problematic
      # url."ssh://git@github.com/".insteadOf = "https://github.com/";
    };
  };

  programs.difftastic = {
    enable = false;
    package = pkgsUnstable.difftastic;
    git.enable = false;
    options.display = "inline";
  };

  programs.jujutsu = {
    enable = true;
    package = pkgsUnstable.jujutsu;
    settings =
      let
        privateCommits = "description(glob:'wip:*') | description(glob:'private:*')";
      in
      {
        user = {
          name = userName;
          email = userEmail;
        };
        # hanging a lot on work laptop
        # fsmonitor.backend = "watchman";
        ui = {
          bookmark-list-sort-keys = [ "committer-date" ];
          conflict-marker-style = "git";
          default-command = [ "log-status" ];
          diff-editor = ":builtin";
          diff-formatter = ":git";
          paginate = "auto";
        };
        colors = {
          "diff token" = {
            underline = false;
            bold = true;
          };
        };
        git = {
          executable-path = "gitunsafe";
          private-commits = privateCommits;
        };
        aliases = {
          add-parent = [
            "util"
            "exec"
            "--"
            "${pkgs.python3}/bin/python"
            ./jj-commands/add-parent.py
          ];
          ap = [ "add-parent" ];
          apt = [
            "add-parent"
            "trunk()"
          ];

          rm-parent = [
            "util"
            "exec"
            "--"
            "${pkgs.python3}/bin/python"
            ./jj-commands/rm-parent.py
          ];
          rp = [ "rm-parent" ];

          # abandon empty
          ae = [ "abandon" "(trunk()..@- & empty()) ~ private_commits() ~ 
description(\"\")" ];

          claude = [ "util" "exec" "--" "bash" "-c" ''
            set -e
            if [[ -z "$1" ]]; then echo "$0: call with a change ID"; exit 1; fi
            change="$1"; shift
            exec claude "/jj $change" "$@"
          '' "jj claude"];

          di = [ "diff" ];
          dn = [
            "diff"
            "--name-only"
          ];
          # diff from trunk
          dt = [
            "diff"
            "-r"
            "trunk()..@"
          ];
          # log to trunk
          # lt = ["log" "--reversed" "-r" "fork_point(trunk() | ancestors(@, 2))::@"];
          lt = [
            "util"
            "exec"
            "--"
            "bash"
            "-c"
            ''
              from=@
              args=()
              for arg in "$@"; do
                if [[ -z "''${from_set-}" && "$arg" != -* ]]; then
                  from=$arg
                  from_set=1
                else
                  args+=("$arg")
                fi
              done
              exec jj log --reversed -r "''${from}::@ | trunk()..''${from} | parents(trunk()..''${from})" "''${args[@]}"
            ''
            "jj-lt"
          ];

          gf = [
            "git"
            "fetch"
          ];
          gp = [
            "git"
            "push"
          ];
          gpnb = [
            "git"
            "push"
            "--allow-new"
            "--bookmark"
          ];

          ghstack = [
            "util"
            "exec"
            "--"
            "${pkgs.nushell}/bin/nu"
            "--no-config-file"
            ./jj-commands/ghstack.nu
          ];

          log-status = [
            "util"
            "exec"
            "--"
            "sh"
            "-c"
            ''
              set -e
              jj lt "$@"
              echo
              jj status --ignore-working-copy "$@"
            ''
            "jj-log-status"
          ];

          # (heads of) my branches (even ahead of bookmarks)
          mb = [
            "log"
            "--reversed"
            "-r"
            "visible_heads() & mine()::"
          ];
          pre-commit = [
            "util"
            "exec"
            "--"
            "${pkgs.bash}/bin/bash"
            "-c"
            ''
              set -euo pipefail

              EMPTY=$(jj log --no-graph -r @ -T 'empty')
              if [[ $EMPTY = "false" ]]; then echo "not on an empty revision"; exit 1; fi

              FROM=$(jj log --no-graph -r "fork_point(trunk() | @)" -T "commit_id")
              TO=$(jj log --no-graph -r "@" -T "commit_id")

              ROOT=$(jj root)
              if [[ -f $ROOT/.jj/repo ]]; then
                # we are in a workspace
                real_repo="$(< "$ROOT/.jj/repo")"
                export GIT_DIR="$(realpath "$real_repo/../../.git")"
                export GIT_WORK_TREE="$ROOT"
              fi

              jj diff --from "$FROM" --to "$TO" -T 'path ++ "\0"' |
                readarray -d "" PATHS

              exec pre-commit run --from="$FROM" --to="$TO" "$@" --files "''${PATHS[@]}"
            ''
            "jj-pre-commit"
          ];
          # rebase on trunk
          # rethink: i don't use this
          # retrunk = [
          #   "util"
          #   "exec"
          #   "--"
          #   "${pkgs.bash}/bin/bash"
          #   "-c"
          #   ''
          #     from="''${1:-@}"
          #     exec jj rebase -b "roots(trunk()..''${from}) & mine() & mutable()" -A 'trunk()'
          #   ''
          #   "jj retrunk"
          # ];

          # rebase on trunk (all new, simpler)
          rot = [ "rebase" "-o" "trunk()" ];

          # split after trunk
          sat = [ "split" "--insert-after" "trunk()" "--insert-before" "@"];
          
          # split before private (commits)
          sbp = [
            "split"
            "--insert-after"
            "heads((trunk()..@) ~ private_commits())"
          ];

          # split to parent
          stp = [
            "util"
            "exec"
            "--"
            "${pkgs.nushell}/bin/nu"
            ./jj-commands/split-to-parent.nu
          ];
          # squash to parent
          qtp = [
            "util"
            "exec"
            "--"
            "${pkgs.nushell}/bin/nu"
            ./jj-commands/squash-to-parent.nu
          ];
          # conflict cause: per conflicted file, the changes that cause it
          conflict-cause = [
            "util"
            "exec"
            "--"
            "${pkgs.nushell}/bin/nu"
            ./jj-commands/conflict-cause.nu
          ];
          cfc = [ "conflict-cause" ];
          tug = [
            "bookmark"
            "move"
            "--from"
            "closest_bookmark(@)"
            "--to"
            "closest_public_nonempty(@)"
          ];
          wup = [
            "workspace"
            "update-stale"
          ];
        };
        revsets = {
          bookmark-advance-from = "exactly(heads(::to & bookmarks()), 1)";
          bookmark-advance-to = "exactly(heads(nonempty(@) ~ private_commits()), 1)";
        };
        revset-aliases = {
          "closest_bookmark(to)" = "heads(first_ancestors(to) & bookmarks())";
          "nonempty(to)" = "::to ~ empty() ~ description(\"\")";
          "closest_nonempty(to)" = "heads(nonempty(to))";
          "closest_public_nonempty(to)" = "heads(nonempty(to) ~ private_commits())";
          # "immutable_heads()" = "builtin_immutable_heads() | tracked_remote_bookmarks() | (trunk().. & ~mine())";
          "immutable_heads()" = "builtin_immutable_heads() | (trunk().. & ~mine())";
          "private_commits()" = privateCommits;
        };
      };
  };

  programs.helix = {
    enable = true;
    package = pkgsUnstable.helix;
  };

  programs.nushell = {
    enable = true;
    package = pkgsUnstable.nushell;
    loadSessionVariables = false; # TODO: review, this is keeping current behaviour
    plugins = with pkgsUnstable.nushellPlugins; [
      # broken for 0.108
      # (pkgsUnstable.callPackage (import ./pkgs/nushell-plugins-nupsql.nix) {})

      formats
      polars

      ## broken in unstable
      # highlight
      # net
      # units
    ];
    configFile.text = lib.concatLines (
      [ "source ${nu-scripts}/modules/formats/from-env.nu" ]
      ++ (lib.pipe
        [
          ./conf/config.nu
          ./conf/local_config.nu
        ]
        [
          (lib.filter lib.pathExists)
          (map builtins.readFile)
        ]
      )
    );
    envFile.text =
      lib.pipe
        [
          ./conf/env.nu
          ./conf/local_env.nu
        ]
        [
          (lib.filter lib.pathExists)
          (map builtins.readFile)
          lib.concatLines
        ];
    enableVtermIntegration = true;
  };

  programs.readline = {
    enable = true;
    variables = {
      editing-mode = "vi";
      keymap = "vi";
      enable-keypad = "on";
    };
  };

  programs.tmux = {
    enable = true;

    clock24 = true;
    escapeTime = 10; # ms, after which it's a person pressing Esc
    keyMode = "vi";
    mouse = true;
    newSession = false;
    shortcut = "s";

    extraConfig = ''
      bind-key C-s send-key C-s

      bind-key a last-pane
      bind-key A last-window
      bind-key C clear-history

      # setw -g remain-on-exit off
      # set-hook -g session-created 'set -g remain-on-exit off'

      set -g mouse on

      bind-key -T prefix s choose-tree -NsO time

      # act like vim
      setw -g mode-keys vi
      bind-key h select-pane -L
      bind-key j select-pane -D
      bind-key k select-pane -U
      bind-key l select-pane -R
      bind-key -r C-h select-window -t :-
      bind-key -r C-l select-window -t :+

      bind-key g copy-mode \; send-key g

      # Copy mode
      setw -g mode-keys vi
      unbind p
      bind-key p paste-buffer
      bind-key -T copy-mode-vi v send-keys -X begin-selection
      bind-key -T copy-mode-vi y send-keys -X copy-selection
      bind-key -T copy-mode-vi Escape send-keys -X cancel

      bind-key R respawn-pane

      # Active pane border
      set -g pane-border-style fg=colour255,bg=colour255
      set -g pane-active-border-style fg=colour70,bg=colour70
    ''
    + (lib.optionalString stdenv.hostPlatform.isDarwin (
      let
        rtun = "${pkgs.reattach-to-user-namespace}/bin/reattach-to-user-namespace";
      in
      ''
        bind-key -T copy-mode-vi y send-keys -X copy-pipe "${rtun} pbcopy"
        bind-key P run-shell "${rtun} pbpaste | tmux load-buffer - && tmux paste-buffer"
        bind-key y run "tmux save-buffer - | ${rtun} pbcopy"
      ''
    ));
  };

  programs.vim = {
    enable = true;
    packageConfigurable = pkgs.vim-full.override {
      config = {
        vim = {
          gui = "none";
        };
      };
    };
    defaultEditor = !guiEnabled;
    extraConfig = builtins.readFile ./conf/vimrc.vim;
  };

  programs.zsh = {
    enable = true;
    dotDir = "${config.xdg.configHome}/zsh";
    envExtra = lib.mkMerge [
      (lib.mkOrder 400 ''
        if [[ -n $ZSH_PROFILE_STARTUP ]]; then zmodload zsh/zprof; fi
      '')
      (lib.mkOrder 1000 (builtins.readFile ./conf/zshenv-local.zsh))
      (lib.mkOrder 1000 ''
        if [[ -n $override_EDITOR ]]; then EDITOR="$override_EDITOR"; fi
      '')
    ];

    initContent = lib.mkMerge [
      (lib.mkOrder 500 (builtins.readFile ./conf/zshrc-early.zsh))
      (lib.mkOrder 1000 (builtins.readFile ./conf/zshrc.zsh))
      (lib.mkOrder 1450 "if [[ -n $ZSH_PROFILE_STARTUP ]]; then zprof; fi")
    ];
  };

  # XXX: nushell integration is currently broken
  # and i don't use fzf much
  programs.fzf.enable = false;

  programs.pandoc.enable = true;
  programs.ripgrep.enable = true;
  programs.yt-dlp.enable = true;

  programs.ssh.enable = !stdenv.hostPlatform.isDarwin;
  programs.rex.enable = !stdenv.hostPlatform.isDarwin;
  services.rex.enable = !stdenv.hostPlatform.isDarwin;

  programs.wezterm = {
    enable = false;
    package = pkgsUnstable.wezterm;
    extraConfig = builtins.readFile ./conf/wezterm.lua;
  };

  programs.zellij = {
    enable = true;
    extraConfig = builtins.readFile ./conf/zellij/config.kdl;
  };
  # xdg.configFile."zellij/config.kdl" = {
  #   source = ./conf/zellij/config.kdl;
  # };

}

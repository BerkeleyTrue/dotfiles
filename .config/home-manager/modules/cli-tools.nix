{inputs, ...}: {
  flake.modules.homeManager.cli-tools = {
    config,
    pkgs,
    lib,
    ...
  }: let
    getOptions = pkgs.getoptions.overrideAttrs (old: {
      doCheck = false; # Will break on yash otherwise
    });

    projects = pkgs.writeShellApplication {
      name = "projects";
      runtimeInputs = [
        pkgs.fd
      ];
      text = ''
        # shellcheck disable=SC2016
        # This script is used to find all the top level git folders in a directory
        _get_git_folders() {
          local dir="$1"
          local git_folder

          # throw error if no directory is passed
          if [ -z "$dir" ]; then
            echo "No directory passed"
            exit 1
          fi

          while read -r git_folder; do
            echo "$git_folder"
          done < <(fd ".git$" "$dir" --type dir --hidden | xargs dirname | xargs realpath | sort)

          while read -r wt_folder; do
            echo "$wt_folder"
          done < <(fd ".bare$" "$dir" --type dir --hidden |\
                    xargs -I {} sh -c 'find "$(dirname {})" -maxdepth 1 -type d ! -name ".*" ! -path "$(dirname {})"' |\
                    xargs realpath | sort)
        }

        _get_git_folders "$@"
      '';
    };

    # grouped brace globs from the f3d.yazi readme, yazi caps preloaders at 16
    f3dRules =
      map (exts: {
        url = "*.{${exts}}";
        run = "f3d";
      }) [
        "3ds,3mf,abc,amf,dae,drc,dxf,fbx,glb,gltf,mdl,obj,off,ply,stl,usd,usda,usdc,usdz,vrml,wrl,x" # Meshes and scenes
        "brep,fcstd,ifc,iges,igs,p21,step,stp,stpnc,xbf" # CAD and BIM
        "bpf,csd,gml,las,laz,pcd,pts,ptx,qi,sbet,slpk" # Point clouds and GIS
        "splat,spz" # Gaussian splats
        "cdf,dcm,ex2,exo,mha,mhd,nc,ncdf,nhdr,nrrd,vdb,vti,vtk,vtkhdf,vtm,vtp,vtr,vts,vtu" # Scientific and volumetric data
      ];
  in {
    catppuccin.eza.enable = true;
    home.packages =
      (with pkgs; [
        age # A simple, modern and secure encryption tool with small explicit keys, no config options, and UNIX-style composability
        antigen # zsh plugin manager
        assimp # 3D model import library, used by f3d.yazi for model stats
        attic-client # Multi-tenant Nix Binary Cache
        babashka # A Clojure babushka for the grey areas of bash
        bind # dns client
        bitwarden-cli # a secure and free password manager for all of your devices
        bluetuith # bluetooth manager tui
        bottom # A cross-platform graphical process/system monitor with a customizable interface and a multitude of features
        claude-code # A command line interface for Claude AI
        codex # A lightweight coding agent that runs in your terminal
        curl # transfer data from or to a server
        delta # A syntax-highlighter for git and diff output
        doggo # Command-line DNS Client for Humans.
        dust # A more intuitive version of du in rust
        eza # A modern replacement for ls
        entr # Run arbitrary commands when files change
        exiftool # Tool to read, write, and edit EXIF meta information
        fd # A simple, fast and user-friendly alternative to find
        fzf # A command-line fuzzy finder
        glow # Render Markdown on the CLI, with pizzazz!
        handlr # Alternative to xdg-open to manage default applications with ease
        harper # Grammar Checker for Developers
        htop # An interactive process viewer
        instaloader # Download public and private instagram accounts
        iputils # Network monitoring tools including ping
        just # A command runner with a makefile-like syntax
        jq # Command-line JSON processor
        lazydocker # simple terminal ui for both docker and docker-compose
        lsof # lists open files
        mermaid-cli # Generation of diagrams and flowcharts from text in a similar manner as markdown
        ngrok # Introspected tunnels to localhost
        p7zip # 7-Zip is a file archiver with a high compression ratio
        playerctl # pause/play music players ci
        podman # A program for managing pods, containers and container images
        podman-tui # Podman Terminal UI
        presenterm # A terminal presentation tool
        procs # A modern replacement for ps written in Rust
        ripgrep-all # ripgrep but also search in Pdfs, zip, and more
        ripgrep # recursively searches directories for a regex pattern
        rsync # Fast incremental file transfer utility
        rustscan # The Modern Port Scanner
        shfmt # A shell parser, formatter, and interpreter (POSIX/Bash/mksh)
        smartmontools # control and monitor storage systems using S.M.A.R.T.
        sops # Simple and flexible tool for managing secrets
        ssh-to-age # convert ssh private keys in ed25519 format to age keys
        tealdeer # A very fast implementation of tldr in Rust
        traceroute # print the route packets trace to network host
        udiskie # Removable disk automounter using udisks
        udisks # access and manipulate disks and media devices
        vimv # batch rename files w/ vim
        wakatime-cli # Command line interface for Wakatime
        wget # The non-interactive network downloader # required by jdownloader
        wiki-tui # A terminal based wikipedia viewer
        wipe # Secure file wiping utility
        wordnet # Lexical database for the English language
        xdotool # Command-line X11 automation tool
        dragon-drop # simple drag and drop source/sink for x11
        xh # Friendly and fast tool for sending HTTP requests,  curl/wget
        yay # yet another aur helper
        yadm # Yet Another Dotfiles Manager
        yt-dlp # A youtube-dl fork with additional features and fixes
        yubikey-manager # A command line tool to manage YubiKeys
        zellij # A terminal workspace and multiplexer
        zoxide # A fast alternative to cd that learns your habits
        zsh # A shell designed for interactive use, although it is also a powerful scripting language
      ])
      ++ [
        (config.lib.nixGL.wrap pkgs.f3d) # Fast and minimalist 3D viewer, renders previews for f3d.yazi
        getOptions # A library for parsing command line options
        projects # A script to find all the top level git folders in a directory
      ];

    xdg.configFile."taskell/config.ini".text = lib.generators.toINI {} {
      general = {
        filename = "kanban.md";
      };

      layout = {
        padding = 1;
        column_width = 30;
        column_padding = 3;
        description_indicator = "≡";
        statusbar = true;
      };

      markdown = {
        title = "##";
        task = "-";
        summary = "    >";
        due = "    @";
        subtask = "    *";
        localTimes = false;
      };
    };

    xdg.configFile."zsh/nix-packages.zsh".source = pkgs.writeText "nix-packages" ''
      source "${pkgs.zsh-vi-mode}/share/zsh-vi-mode/zsh-vi-mode.plugin.zsh"

      function y() {
        local tmp="$(mktemp -t "yazi-cwd.XXXXX")"
        command yazi "$@" --cwd-file="$tmp"
        if cwd="$(<"$tmp")" && [ -n "$cwd" ] && [ "$cwd" != "$PWD" ]; then
          builtin cd -- "$cwd"
        fi
        rm -f -- "$tmp"
      }
    '';

    xdg.configFile."containers/registries.conf".text = ''
      unqualified-search-registries = ["docker.io"]

      [[registry]]
      prefix = "docker.io"
      insecure = false
      blocked = false
      location = "docker.io"
    '';

    catppuccin.bat.enable = true;
    catppuccin.lazygit.enable = true;
    programs = {
      # A cat(1) clone with wings
      bat = {
        enable = true;

        config.map-syntax = [
          "*.fnl:Clojure"
          "*.templ:Go"
          "flake.lock:JSON"
        ];

        extraPackages = with pkgs.bat-extras; [
          batman
          batpipe
        ];
      };

      direnv = {
        enable = true;
        nix-direnv.enable = true;
      };

      atuin = {
        enable = true;
        settings = {
          enter_accept = false;
          keymap_mode = "vim-normal";
          inline_height = 20;
        };
      };

      # Blazingly fast terminal file manager
      yazi = {
        enable = true;
        plugins = {
          f3d = inputs.f3d-yazi;
          zoom = pkgs.yaziPlugins.zoom; # f3d.yazi hands zooming non-model files over to it
          glow = pkgs.yaziPlugins.glow;
        };
        keymap.mgr.prepend_keymap = [
          {
            on = "<A-=>";
            run = "plugin f3d 1";
            desc = "Zoom in preview";
          }
          {
            on = "<A-->"; # plain `-` is yazi's symlink key
            run = "plugin f3d -1";
            desc = "Zoom out preview";
          }
          {
            on = ["g" "."];
            run = "hidden toggle";
            desc = "toggle showing hidden files";
          }
        ];
        settings = {
          mgr = {
            show_hidden = false;
          };
          plugin = {
            prepend_preloaders = f3dRules;
            prepend_previewers = f3dRules;
            prepend_spotters = f3dRules;
          };
          opener.open = [
            {
              run = ''xdg-open %s1'';
              desc = "Open";
              orphan = true;
            }
          ];
          opener.play = [
            {
              run = ''mpv %s'';
              desc = "play video";
              orphan = true;
            }
          ];
        };
      };

      lazygit = {
        enable = true;
        settings = {
          customCommands = [
            {
              key = "w";
              context = "files";
              command = "git commit --no-verify";
              description = "Commit without verifying";
              output = "terminal";
            }
          ];
          gui.theme = {
            selectedLineBgColor = ["default"];
          };
        };
      };
    };
  };
}

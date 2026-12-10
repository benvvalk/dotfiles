{ config, pkgs, inputs, system, ... }: {

    # Allow unfree packages (e.g. proprietary software)
    # Note: I initially added this for `claude-code`.
    nixpkgs.config.allowUnfree = true;

    # Note: In order to create a normal python virtual
    # environment for `sponsoredissues.org`,
    # I needed to add the following packages:
    # `postgresql`, `postgresql.pg_config`, `python3`, `pyright`.
    # See my notes from Dec 16, 2025 for further
    # reminders/explanation.
    home = {
        username = "benv";
        homeDirectory = "/home/benv";
        packages = with pkgs; [
            alsa-utils # for `alsamixer`
            argc # command-line arguments parsing tool for bash
            claude-code # terminal-based LLM agent
            claude-agent-acp # needed for using Claude Code with `agent-shell` in emacs
            inputs.nixpkgs-demucs-rs.legacyPackages.${system}.demucs-rs # stem splitter (split MP3 into separate tracks per instrument)
            direnv # for emacs-direnv
            inputs.nixpkgs-unstable.legacyPackages.${system}.doctl # DigitalOcean CLI
            evince # PDF viewer
            inputs.nixpkgs-emacs.legacyPackages.${system}.emacs # emacs-29.4
            filezilla # graphical FTP client
            ffmpeg # CLI tool for video editing/processing
            flameshot # screenshot tool
            gcc # `org-roam` needs this to auto-compile its own `sqlite` binary
            gcr # added because of advice here: https://mynixos.com/home-manager/option/services.gpg-agent.pinentry.package
            gdb # GNU debugger
            gh # GitHub CLI tool
            gimp # GNU Image Manipulation Program
            go # golang compiler and CLI tools
            gnome-terminal # terminal emulator
            gnumake # GNU Make build utility
            gron # transform JSON to a line-based format (make it greppable)
            google-chrome # web browser
            gparted # view/edit/format drive partitions
            imagemagick # command-line tools for image processing
            inetutils # for `telnet`
            inkscape # SVG editor
            jq # querying/transforming JSON data
            kdePackages.kruler # simple pixel ruler
            killall # kill processes by name
            libreoffice # FOSS alternative to Microsoft Office suite (Word, Excel, etc.)
            marktext # Markdown editor
            moonlight-qt # remote desktop client for Sunshine game streaming server
            nautilus # GNOME file manager
            nodejs-slim # for tree-sitter, for elisp-tred development
            (pass.withExtensions (exts: [exts.pass-otp])) # copied from: https://b2g.h11e.de/2024/07/pass-ext/
            pyright # Python linter / LSP server
            python3 # for local `sponsoredissues.org` development
            qbittorrent
            ripgrep # for `M-x rg` in emacs
            satty # screenshot annotation tool
            sox # mix .wav files
            sqlite # for `benv/firefox-visit-history-url` in emacs
            swappy # screenshot annotation tool
            tree-sitter # tree-sitter CLI, for Elisp-Tred development
            unixtools.netstat # classic Unix networking util
            unzip
            yq # query tool for JSON and YAML
            inputs.nixpkgs-yt-dlp.legacyPackages.${system}.yt-dlp # YouTube video/audio downloader and streamer (CLI)
            vlc # video player
            xkill # click on X11 window to kill it

            (writeShellApplication {
                name = "trash";
                text = ''
                #!/usr/bin/env bash
                set -eu -o pipefail

                mkdir -p ~/trash
                mv --backup=numbered "$@" ~/trash
                '';
            })

            (writeShellApplication {
                name = "backup";
                text = ''
                #!/usr/bin/env bash
                set -eu -o pipefail

                mkdir -p ~/backup
                cp --recursive --backup=numbered "$@" ~/backup
                '';
            })
        ];
        # Extra directories to add to PATH.
        sessionPath = [ "$HOME/bin" ];
    };

    # Let home-manager install/update its own binary.
    programs.home-manager.enable = true;

    programs.bash = {
        enable = true;
        profileExtra = ''
            export MANPATH=$HOME/.nix-profile/share/man

            # Symlink shared `.gnupg`/`.ssh`/`.password-store` files/dirs from
            # Syncthing folder to my home directory.
            #
            # Note 1: On a new machine, the source directories under `~/Sync`
            # (e.g. `~/Sync/.gnupg`) will not exist until I've done the initial
            # setup of Syncthing in the web UI, which has to be done manually.
            # (See notes in Syncthing section of this file.)
            #
            # Note 2: `cp -s` creates symlinks instead of copying files, and
            # `cp --update=none` tells `cp` not to replace any files that
            # already exist in the destination directory. The latter is important
            # because `home.nix` automatically creates the `.gnupg/` and `.ssh/`,
            # and some of the configuration files inside those directories. But
            # `home.nix` does not automatically generate the gpg/ssh keys, which
            # is why I copy them from my `~/Sync` folder.I

            if [ -d Sync/.ssh ]; then
               cp --update=none -as ~/Sync/.ssh/*ed* ~/.ssh
            fi
            if [ -d Sync/.gnupg ]; then
               cp --update=none -as ~/Sync/.gnupg/* ~/.gnupg/
            fi
            if [ ! -e .password-store -a -d Sync/.password-store ]; then
               ln -s Sync/.password-store .
            fi

            # Symlink my dotfiles into my home directory.
            #
            # Note: It does no harm to repeatedly run `stow` on a directory
            # from my `~/dotfiles` directory. The operation is idempotent,
            # so I don't need check if the target files/directories already exist
            # (e.g. `~/.emacs.d`).

            if [ ! -e .emacs.d -a -d dotfiles/emacs-redux ]; then stow --dir=dotfiles emacs-redux; fi
        '';
    };

    # Allow home-manager to clobber existing config file (if any).
    #
    # This means that all Plover settings are lost when I run
    # `home-manager switch`. In particular, I need to manually
    # reconfigure the Plover machine settings (keyboard device file)
    # and the dictionary list in the Plover GUI. (Note: I recorded my
    # dictionary list below, so that I can easily restore it.)
    #
    # NOTE: I've noticed that my settings are preserved if the Plover
    # GUI is open when I run `home-manager switch`, probably because
    # the GUI automatically saves the working config to disk.
    #
    # IDEA: I could also pass the `-b $FILE_EXTENSION` option to
    # `home-manager switch`, but I would need to embed the date or
    # some other unique identifier in `$FILE_EXTENSION`, otherwise the
    # `home-manager switch` will fail on the second run because the
    # backup file already exists. Also, I would need replace the new
    # Nix-generated config file with the backup file in order to
    # restore my settings (perhaps with a custom script).

    home.file.".mozilla/firefox/profiles.ini".force = true;

    programs.firefox =  {
        enable = true;
        profiles.benv = {
          extensions.packages = with inputs.firefox-addons.packages.${system}; [
              tridactyl
              ublock-origin
          ];
        };
    };

    # Make the `gpg` binary available on PATH.
    #
    # Note: The main part of my gpg-related configuration is in the
    # `services.gpg-agent` block below.
    programs.gpg = {
        enable = true;
    };

    # Plover configuration.
    #
    # Note: `plover-flake` doesn't seem to have any options for
    # automatically configuring the dictionary list, so I still need
    # to do that manually in the Plover GUI.
    #
    # Here is my dictionary list:
    #
    # ~/dotfiles/plover/ben-fingerspelling.py
    # ~/dotfiles/plover/attached-numbers.py
    # ~/dotfiles/plover/emily-modifiers.py
    # ~/dotfiles/plover/emily-symbols.py
    # ~/dotfiles/plover/user.json
    # ~/.config/plover/commands.json (e.g. TKUPT -> update dictionary)
    # ~/.config/plover/main.json

    # Allow home-manager to clobber existing file (if any).
    home.file.".config/plover/plover.cfg".force = true;

    imports = [
        inputs.plover-flake.homeManagerModules.plover
    ];

    programs.plover = {
      enable = true;
      package = inputs.plover-flake.packages.${system}.plover.withPlugins (
        ps: with ps; [
            plover-python-dictionary
        ]
      );
      settings = {
          "Machine Configuration" = {
            machine_type = "Gemini PR";
            auto_start = true;
          };
      };
    };

    programs.ssh = {
      enable = true;
      enableDefaultConfig = false;
      matchBlocks = {
        "bitbucket.org" = {
          user = "git";
          identityFile = "~/.ssh/benvvalk_ed25519";
        };
        "github.com" = {
          user = "git";
          identityFile = "~/.ssh/benvvalk_ed25519";
        };
        "github-awesomesauce" = {
          user = "git";
          hostname = "github.com";
          identityFile = "~/.ssh/awesomesauce_ed25519";
        };
      };
    };

    # gpg-agent configuration
    #
    # Note: Setting `enableScDaemon = false` fixed a problem with
    # `gpg-agent` hanging for ~20 seconds before prompting me for a
    # password. Setting `noAllowExternalCache = true` is also a common
    # solution to the hanging problem, although it had no effect in my
    # case (it does no harm to set it anyway).
    services.gpg-agent = {
        enable = true;
        enableScDaemon = false; # smart card daemon (for devices like YubiKey)
        pinentry.package = pkgs.pinentry-gnome3;
        noAllowExternalCache = true; # https://superuser.com/a/1792323
    };

    # Automatically start Syncthing as a user-level systemd service.
    #
    # Note: I need to do the initial setup of Syncthing manually:
    #
    # (1) On my Mac M1 Mini, share the "~/Sync" folder to this machine.
    # (2) On this machine, approve connection with Mac M1 Mini and accept
    #     its offer to share the "~/Sync" folder.
    # (3) On this machine, go to the web UI (localhost:8384) and
    #     set the GUI user/password. Use the user/password from
    #     my password store so that I won't forget it.
    #
    # Previously, I tried making a very fancy/automated Syncthing
    # setup as a system-level service in `configuration.nix`. However,
    # I ran into a roadblock when trying to automatically set the
    # Syncthing GUI user/password using `sops-nix`. The problem was
    # that the Nix configuration option for the GUI password had to be
    # set from an inline string, whereas `sops-nix` requires reading
    # the password from an encrypted file.
    #
    # My abandoned attempt to make an automated Syncthing setup is on
    # the `nixos/syncthing-as-system-service` branch of my `dotfiles`
    # repo.
    services.syncthing = {
       enable = true;
    };
}

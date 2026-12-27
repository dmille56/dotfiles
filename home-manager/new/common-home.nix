{
  pkgs,
  config,
  lib,
  yaziFlavors ? null,
  tmuxFzfLinks ? null,
  kokoroOnnxPkgs ? pkgs,
  ...
}:
  let
  constants = import ./common-constants.nix;
  polybarHasBattery = (config.home.sessionVariables.MY_MACHINE_ID or "") == "laptop";
  polybarBattery = pkgs.writeShellApplication {
    name = "polybar-battery";
    text = builtins.readFile ../../nix/polybar-battery.sh;
  };
  tmuxDisplayEnv = pkgs.writeShellApplication {
    name = "tmux-display-env";
    runtimeInputs = [ pkgs.python3 pkgs.tmux ];
    text = ''
      exec python3 ${../../nix/tmux-display-env.py} "$@"
    '';
  };
  xmonadHomeDir = "${config.home.homeDirectory}/.xmonad";
  xmonadCompiledBin = "${xmonadHomeDir}/xmonad-x86_64-linux";
  xmonadBuiltFromMarker = "${xmonadHomeDir}/.xmonad-built-from";
  blenderMcp = pkgs.callPackage ../../nix/blender-mcp.nix {};
  blenderMcpCommand = "${blenderMcp}/bin/mcp-for-blender";
  comfyMcp = pkgs.callPackage ../../nix/comfy-mcp.nix {};
  comfyCli = pkgs.callPackage ../../nix/comfy-cli.nix {};
  comfyMcpCommand = pkgs.writeShellScript "comfy-mcp-local" ''
    export COMFY_LOCAL_URL=http://127.0.0.1:8188
    export COMFY_BIN=${comfyCli}/bin/comfy
    exec ${comfyMcp}/bin/comfy-mcp
  '';
  godotMcpCommand = "${pkgs.godot-mcp}/bin/godot-mcp";
  godotMcpEnv = {
    GODOT_PATH = "${pkgs.godot}/bin/godot";
    DEBUG = "true";
  };
  rofiBuku = import ../../nix/rofi-buku.nix { inherit pkgs; };
  bukuFixed = rofiBuku.passthru.buku;
  gooseConfig = pkgs.writeText "goose-config.yaml" (builtins.toJSON {
    active_provider = "openrouter";
    providers.openrouter = {
      enabled = true;
      model = "~deepseek/deepseek-flash-latest";
      configured = true;
    };
    GOOSE_MODE = "auto";
    extensions = {
      developer = {
        name = "developer";
        enabled = true;
        bundled = true;
        type = "builtin";
        timeout = 300;
      };
      playwright = {
        name = "playwright";
        display_name = "Playwright";
        enabled = true;
        type = "stdio";
        cmd = "${pkgs.playwright-mcp}/bin/playwright-mcp";
        args = [
          "--cdp-endpoint" "http://127.0.0.1:9222"
          "--output-dir" "/tmp/playwright-mcp"
          "--output-max-size" "157286400"
        ];
        envs = {
          PLAYWRIGHT_MCP_USER_DATA_DIR = "${config.home.homeDirectory}/.local/share/chromium-playwright";
          PLAYWRIGHT_MCP_ISOLATED = "false";
        };
        timeout = 300;
      };
      self-driving-resume = {
        name = "self-driving-resume";
        display_name = "Self Driving Resume";
        enabled = true;
        type = "streamable_http";
        uri = "http://localhost:8000/mcp/";
        timeout = 300;
      };
      android = {
        name = "android";
        display_name = "Android";
        enabled = true;
        type = "stdio";
        cmd = "${pkgs.callPackage ../../nix/scrcpy-mcp.nix {}}/bin/scrcpy-mcp";
        timeout = 300;
      };
      comfy-local = {
        name = "comfy-local";
        display_name = "ComfyUI";
        enabled = true;
        type = "stdio";
        cmd = "${comfyMcpCommand}";
        timeout = 600;
      };
      blender = {
        name = "blender";
        display_name = "Blender";
        enabled = true;
        type = "stdio";
        cmd = blenderMcpCommand;
        timeout = 300;
      };
      godot = {
        name = "godot";
        display_name = "Godot";
        enabled = true;
        type = "stdio";
        cmd = godotMcpCommand;
        envs = godotMcpEnv;
        timeout = 300;
      };
    };
  });
  # GHC (with xmonad + contrib) used to compile the xmonad config; keeps the
  # compiled binary in sync with the HM-managed sources (mtime hints alone are
  # unreliable across symlink swaps, which caused hangs on login).
  xmonadGhc = pkgs.haskellPackages.ghcWithPackages (hs: [
    hs.xmonad
    hs.xmonad-contrib
  ]);
  gituWrapped = pkgs.writeShellApplication {
    name = "gitu";
    text = ''
      export GIT_CONFIG_COUNT=1
      export GIT_CONFIG_KEY_0=color.ui
      export GIT_CONFIG_VALUE_0=never
      exec ${pkgs.gitu}/bin/gitu "$@"
    '';
  };
  chromiumPlaywright = pkgs.writeShellApplication {
    name = "chromium-playwright";
    text = ''
      exec ${pkgs.chromium}/bin/chromium \
        --class=Chromium-Playwright \
        --remote-debugging-port=9222 \
        --user-data-dir="${config.home.homeDirectory}/.local/share/chromium-playwright" \
        "$@"
    '';
  };
  chromiumPlaywrightXvfbSession = pkgs.writeShellApplication {
    name = "chromium-playwright-xvfb-session";
    runtimeInputs = [ pkgs.coreutils pkgs.openbox pkgs.xdpyinfo pkgs.xvfb pkgs.x11vnc ];
    text = ''
      display=":99"
      Xvfb "$display" -screen 0 1920x1080x24 -nolisten tcp &
      xvfb_pid=$!
      vnc_pid=""
      wm_pid=""

      cleanup() {
        if [ -n "$wm_pid" ]; then
          kill "$wm_pid" 2>/dev/null || true
          wait "$wm_pid" 2>/dev/null || true
        fi
        if [ -n "$vnc_pid" ]; then
          kill "$vnc_pid" 2>/dev/null || true
          wait "$vnc_pid" 2>/dev/null || true
        fi
        kill "$xvfb_pid" 2>/dev/null || true
        wait "$xvfb_pid" 2>/dev/null || true
      }
      trap cleanup EXIT

      ready=false
      for _ in $(seq 1 50); do
        if xdpyinfo -display "$display" >/dev/null 2>&1; then
          ready=true
          break
        fi
        if ! kill -0 "$xvfb_pid" 2>/dev/null; then
          echo "Xvfb failed to start on $display" >&2
          exit 1
        fi
        sleep 0.1
      done
      if [ "$ready" != true ]; then
        echo "Timed out waiting for Xvfb on $display" >&2
        exit 1
      fi

      DISPLAY="$display" openbox &
      wm_pid=$!
      x11vnc -display "$display" -localhost -nopw -forever -shared -rfbport 5901 &
      vnc_pid=$!
      sleep 0.5
      if ! kill -0 "$vnc_pid" 2>/dev/null; then
        echo "x11vnc failed to start; check whether port 5901 is already in use" >&2
        exit 1
      fi

      echo "Playwright Chromium is visible via: chromium-playwright-xvfb-view" >&2
      DISPLAY="$display" ${pkgs.chromium}/bin/chromium \
        --class=Chromium-Playwright \
        --remote-debugging-port=9222 \
        --user-data-dir="${config.home.homeDirectory}/.local/share/chromium-playwright" \
        "$@"
    '';
  };
  chromiumPlaywrightXvfbStart = pkgs.writeShellApplication {
    name = "chromium-playwright-xvfb";
    runtimeInputs = [ pkgs.systemd ];
    text = ''
      exec systemctl --user start chromium-playwright-xvfb.service
    '';
  };
  chromiumPlaywrightXvfbStop = pkgs.writeShellApplication {
    name = "chromium-playwright-xvfb-stop";
    runtimeInputs = [ pkgs.systemd ];
    text = ''
      exec systemctl --user stop chromium-playwright-xvfb.service
    '';
  };
  chromiumPlaywrightXvfbView = pkgs.writeShellApplication {
    name = "chromium-playwright-xvfb-view";
    text = ''
      exec ${pkgs.tigervnc}/bin/vncviewer 127.0.0.1::5901 "$@"
    '';
  };
  playwrightCliConfig = builtins.toJSON {
    browser.cdpEndpoint = "http://127.0.0.1:9222";
    saveSession = true;
    sharedBrowserContext = true;
  };
  playwrightCliInstall = pkgs.writeShellApplication {
    name = "playwright-cli-install";
    runtimeInputs = [ pkgs.nodejs ];
    text = ''
      set -eu
      npm_prefix="${config.home.homeDirectory}/.local/share/npm-global"
      cli_package="$npm_prefix/lib/node_modules/@playwright/cli"
      cli_bin="$npm_prefix/bin/playwright-cli"

      if [ ! -d "$cli_package" ]; then
        npm install --global --prefix "$npm_prefix" @playwright/cli@latest
      fi

      "$cli_bin" install --skills=agents -g
    '';
  };
  kokoroModels = import ../../nix/kokoro-tts.nix { pkgs = kokoroOnnxPkgs; exposeModels = true; };
  pkgsWithRangerHighlightFix = pkgs.extend (final: prev: {
    # highlight's shellscript patch is already applied upstream in current nixpkgs.
    highlight = prev.highlight.overrideAttrs (_old: { patches = []; });
  });

  sweetIconsRepo = builtins.fetchGit {
    url = "https://github.com/EliverLara/Sweet-folders";
    rev = "40a5d36e50437901c7eaa1119bb9ae8006e2fe5c";
  };
  gtkDraculaRepo = builtins.fetchGit {
    url = "https://github.com/dracula/gtk";
    rev = "2618a035409d65e0a1e4da1909ae1b5fd6a796fd";
  };
in
with constants;
{
  imports = [ ./pi-coding-agent.nix ./plannotator.nix ];

  # :NOTE: misc settings

  programs.home-manager.enable = true; # obviously we need to enable home-manager

  # :NOTE: lib.mkDefault makes it so the setting can be overrun in home.nix
  xsession.enable = lib.mkDefault true;
  xsession.initExtra = ''
    ${tmuxDisplayEnv}/bin/tmux-display-env save-local
  '';
  fonts.fontconfig.enable = lib.mkDefault true;

  services.xscreensaver.enable = true;

  # XScreenSaver 6 uses separate graphics/auth helpers, which don't match the
  # xscreensaver.* resources generated by services.xscreensaver.settings.
  # All helpers read this native config; a single program keeps selection stable.
  home.file.".xscreensaver".text = ''
    timeout: 0:30:00
    mode: one
    selected: 0
    programs: GL: ${config.services.xscreensaver.package}/libexec/xscreensaver/glmatrix --root
    dialogTheme: dracula
  '';

  # XMonad starts this service explicitly; other desktop sessions leave it stopped.
  systemd.user.services.greenclip = {
    Unit = {
      Description = "Greenclip clipboard manager";
      After = ["graphical-session-pre.target"];
      PartOf = ["graphical-session.target"];
    };
    Service = {
      ExecStart = "${pkgs.haskellPackages.greenclip}/bin/greenclip daemon";
      Restart = "on-failure";
      RestartSec = 1;
    };
  };

  systemd.user.services.chromium-playwright-xvfb = {
    Unit = {
      Description = "Visible Playwright Chromium on a virtual display";
      PartOf = [ "graphical-session.target" ];
    };
    Service = {
      ExecStart = "${chromiumPlaywrightXvfbSession}/bin/chromium-playwright-xvfb-session";
      Restart = "on-failure";
    };
  };

  home.username = lib.mkDefault "${my-username}";
  home.homeDirectory = lib.mkDefault "${my-home-dir}";
  home.stateVersion = lib.mkDefault "23.11"; # To figure this out you can comment out the line and see what version it expected.

  # :NOTE: enable automatic nix garbage collection
  nix.gc = {
    automatic = lib.mkDefault true;
    dates = lib.mkDefault "daily";
    # Optional: options to pass to nix-collect-garbage, e.g., "--delete-older-than 30d"
    options = lib.mkDefault "--delete-older-than 14d";
  };

  # :NOTE: packages config
  # :NOTE: Lists automatically merge, so this all gets added to home.nix's packages
  resumeQna.enable = true;
  jobApply.enable = true;

  home.packages = with pkgs; [
    tmuxDisplayEnv
    chromiumPlaywright
    chromiumPlaywrightXvfbStart
    chromiumPlaywrightXvfbStop
    chromiumPlaywrightXvfbView
    playwrightCliInstall
    picom-pijulius
    #terminal
    nano
    micro
    kakoune
    helix
    vim
    # vimgolf
    # pacvim
    curl
    git
    sshfs
    git-credential-oauth
    gogcli
    gcc # provides cc for treesit grammar compilation
    ((emacsPackagesFor emacs-gtk).emacsWithPackages (epkgs: [
      epkgs.vterm
      epkgs.w3m
      epkgs.jinx
    ]))
    eask-cli # emacs eask
    # zsh
    networkmanager
    lorri
    # python313Packages.python-lsp-server # :NOTE: don't include these python packages directly since it can cause environment mismatches
    # python313Packages.ruff
    yaml-language-server
    typescript-language-server
    lua-language-server

    # fonts
    emacs-all-the-icons-fonts
    font-awesome

    # minimal nerd fonts
    nerd-fonts.symbols-only
    nerd-fonts.meslo-lg
    nerd-fonts.fira-code
    nerd-fonts.jetbrains-mono
    nerd-fonts.iosevka
    nerd-fonts.hack
    nerd-fonts.dejavu-sans-mono
    dejavu_fonts
    nerd-fonts.noto

    # optional nerd fonts
    nerd-fonts.caskaydia-mono
    nerd-fonts.roboto-mono
    nerd-fonts.ubuntu-mono
    nerd-fonts.ubuntu
    nerd-fonts.inconsolata
    nerd-fonts.inconsolata-go
    nerd-fonts.inconsolata-lgc
    nerd-fonts.proggy-clean-tt
    nerd-fonts.terminess-ttf
    nerd-fonts.sauce-code-pro
    nerd-fonts.iosevka-term-slab
    nerd-fonts.fira-mono

    # ubuntu font
    ubuntu-classic

    powershell
    tmux
    # The Python wheel registers its metadata under ranger-fm.
    (pkgsWithRangerHighlightFix.ranger.overrideAttrs (old:
      lib.optionalAttrs (old.version == "1.9.4-unstable-2026-11-26") {
        pname = "ranger-fm";
      }))
    fzf
    python3
    ripgrep

    # haskell
    stack
    ormolu

    # rust
    cargo

    # node
    nodejs

    gnupg
    pass
    age
    sops

    bat
    eza # exa
    fd
    bottom
    delta

    cmus
    pandoc

    xclip
    powerline-fonts

    warpd

    # ai
    aider-chat-full
    claude-code
    opencode
    llm-agents.goose-cli
    llm-agents.cline
    llm-agents.herdr
    llm-agents.collie
    codex
    bubblewrap
    # gemini-cli is marked for removal in nixpkgs.
    # codex-acp
    claude-agent-acp
    # ollama

    # :NOTE: AI controllable browsers... experimenting with these currently
    # llm-agents.terminal-browser
    playwright-mcp

    llm-agents.rtk
    llm-agents.tuicr
    opentmux # :NOTE: for opencode
    jobspy-plugin

    sqlite-interactive

    #tuir # rtv
    ddgr
    # Buku 5.1.1 still reports 5.1 in its Python package metadata.
    bukuFixed
    w3m
    ncdu
    youtube-tui
    yt-dlp
    ytfzf
    piper-tts
    # csvtool
    ueberzugpp
    lazygit
    git-repo-updater # gitup
    fastfetch

    # (import ../../nix/twitchy.nix) # :TODO: fix
    # (import ../../nix/twitchy-rofi-script.nix)
    (import ../../nix/search-ddg-script.nix)
    # (import ../nix/twitchy-play-emacs.nix)
    # (import ../nix/ChatGPT/ChatGPT-CLI.nix)
    (import ../../nix/ytcomments.nix { inherit pkgs; })
    (import ../../nix/play-yt-script.nix)
    (import ../../nix/play-yt-script-format.nix)
    rofiBuku
    (import ../../nix/my-tts.nix)
    (import ../../nix/kokoro-tts.nix { pkgs = kokoroOnnxPkgs; })
    (import ../../nix/trayer-padding-icon.nix { inherit stdenv; })
    (import ../../nix/fireplace.nix {
      inherit
        lib
        stdenv
        fetchgit
        ncurses5
        ;
    })
    (import ../../nix/glow-org.nix { inherit pkgs; })

    # milli CLI (rendering engine)
    (callPackage ../../nix/milli-cli.nix {})


    cmatrix
    neo
    snowmachine
    lolcat
    nixfmt
    libvterm
    libtool

    awscli2

    (haskellPackages.greenclip)
    bluez
    bluez-tools

    # graphical apps

    firefox-bin
    chromium
    google-chrome
    
    blender
    blenderMcp
    godot
    godot-mcp

    # terminal editors
    xterm
    # termonad # :TODO: figure out why this broke
    alacritty
    wezterm
    kitty
    neovide

    mplayer
    alsa-lib
    ffmpeg-full
    mpv
    vlc
    freetube
    cheese
    pavucontrol
    pasystray
    playerctl

    # rofi
    rofi-bluetooth
    rofi-power-menu
    yad # :NOTE: to make sys tray program for rofi-power-menu
    jgmenu
    wmctrl # :NOTE: to make rofi-games work with steam properly

    xdotool
    noto-fonts-color-emoji

    gmrun
    dmenu

    #video editing
    # shotcut

    # realvnc-vnc-viewer # disabled for now
    gimp-with-plugins
    flameshot
    # obs-studio

    xscreensaver
    feh
    xmobar
    polybar
    stalonetray
    xwininfo

    lite-xl
    gnome-system-monitor
    seahorse
    pkgs.meld
    thunar
    pcmanfm

    streamlink

    vbam
    # dolphin-emu
    # mupen64plus
    # snes9x-gtk
    keepassxc
    spotify
    spotify-player
    blanket

    # vscode
    vscode-fhs
    blueman
    # darktable
    scrcpy
    android-tools
    (callPackage ../../nix/scrcpy-mcp.nix {})
    redshift
    xmodmap

    sway-launcher-desktop # :NOTE: added
    clock-rs # :NOTE: added
    gituWrapped # :NOTE: gitu's diff parser needs uncolored git output
    glow # :NOTE: added
    tree # :NOTE: added
    xclock # :NOTE: added
    postman # :NOTE: added
    jq # :NOTE: added
    libreoffice # :NOTE: added
    visidata # :NOTE: added
    drawiterm # :NOTE: added
    alsa-utils # :NOTE: added
    asciinema # :NOTE: added
    asciinema-agg # :NOTE: added
  ];

  # Point Playwright CLI at the same long-running Chromium instance/profile
  # used by Playwright MCP. The CLI reads this global config automatically.
  home.file.".playwright/cli.config.json".text = playwrightCliConfig;

  home.activation.installPlaywrightCli = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    ${playwrightCliInstall}/bin/playwright-cli-install
  '';

  # Enable Interface: MCP for Blender in Blender's Add-ons preferences, then
  # start the server from the 3D viewport sidebar.
  xdg.configFile."blender/${lib.versions.majorMinor pkgs.blender.version}/scripts/addons/blender_mcp.py".source =
    "${blenderMcp}/share/blender-mcp/blender_mcp.py";

  # Codex keeps its own mutable configuration. Register once and use the
  # profile command so subsequent Home Manager upgrades update the server.
  home.activation.registerBlenderMcp = lib.hm.dag.entryAfter [ "installPackages" ] ''
    if ! ${pkgs.codex}/bin/codex mcp get blender >/dev/null 2>&1; then
      run ${pkgs.codex}/bin/codex mcp add blender -- ${config.home.profileDirectory}/bin/mcp-for-blender
    fi
  '';

  home.activation.registerComfyMcp = lib.hm.dag.entryAfter [ "installPackages" ] ''
    if ! ${pkgs.codex}/bin/codex mcp get comfy-local >/dev/null 2>&1; then
      run ${pkgs.codex}/bin/codex mcp add comfy-local -- ${comfyMcpCommand}
    fi
  '';

  home.activation.registerGodotMcp = lib.hm.dag.entryAfter [ "installPackages" ] ''
    if ! ${pkgs.codex}/bin/codex mcp get godot >/dev/null 2>&1; then
      run ${pkgs.codex}/bin/codex mcp add godot \
        --env GODOT_PATH=${pkgs.godot}/bin/godot \
        --env DEBUG=true \
        -- ${config.home.profileDirectory}/bin/godot-mcp
    fi
  '';

  # :NOTE: programs config starts here

  programs.yazi = {
    enable = true;
    enableZshIntegration = true;

    keymap.mgr.prepend_keymap = [
      { on = "q"; run = "close"; desc = "Close the current tab or quit"; }
      { on = [ "t" "n" ]; run = "tab_create --current"; desc = "Create a new tab in CWD"; }
      { on = [ "g" "t" ]; run = "tab_switch 1 --relative"; desc = "Switch to next tab"; }
      { on = [ "g" "T" ]; run = "tab_switch -1 --relative"; desc = "Switch to previous tab"; }
      { on = [ "g" "R" ]; run = "plugin trash"; desc = "Go to trash bin"; }
    ];

    flavors = lib.optionalAttrs (yaziFlavors != null) {
      dracula = yaziFlavors + "/dracula.yazi";
    };
    shellWrapperName = "y";
    theme.flavor.dark = "dracula";
  };

  xdg.desktopEntries.yazi = {
    name = "Yazi";
    exec = "${pkgs.alacritty}/bin/alacritty -e ${pkgs.yazi}/bin/yazi %f";
    terminal = false;
    type = "Application";
    mimeType = [ "inode/directory" ];
  };

  xdg.mimeApps = {
    enable = true;
    defaultApplications = {
      "inode/directory" = [ "yazi.desktop" ];
      "x-scheme-handler/http" = [ "firefox.desktop" ];
      "x-scheme-handler/https" = [ "firefox.desktop" ];
      "x-scheme-handler/chrome" = [ "firefox.desktop" ];
      "text/html" = [ "firefox.desktop" ];
      "application/x-extension-htm" = [ "firefox.desktop" ];
      "application/x-extension-html" = [ "firefox.desktop" ];
      "application/x-extension-shtml" = [ "firefox.desktop" ];
      "application/xhtml+xml" = [ "firefox.desktop" ];
      "application/x-extension-xhtml" = [ "firefox.desktop" ];
      "application/x-extension-xht" = [ "firefox.desktop" ];
      "x-scheme-handler/postman" = [ "Postman.desktop" ];
      "x-scheme-handler/claude-cli" = [ "claude-code-url-handler.desktop" ];
      "x-scheme-handler/freetube" = [ "freetube.desktop" ];
    };
    associations.added = {
      "x-scheme-handler/http" = [ "firefox.desktop" ];
      "x-scheme-handler/https" = [ "firefox.desktop" ];
      "x-scheme-handler/chrome" = [ "firefox.desktop" ];
      "text/html" = [ "firefox.desktop" ];
      "application/x-extension-htm" = [ "firefox.desktop" ];
      "application/x-extension-html" = [ "firefox.desktop" ];
      "application/x-extension-shtml" = [ "firefox.desktop" ];
      "application/xhtml+xml" = [ "firefox.desktop" ];
      "application/x-extension-xhtml" = [ "firefox.desktop" ];
      "application/x-extension-xht" = [ "firefox.desktop" ];
      "video/x-matroska" = [ "mpv.desktop" ];
      "text/plain" = [ "neovide.desktop" ];
      "application/pdf" = [ "firefox.desktop" ];
    };
  };

  programs.fzf = {
    enable = lib.mkDefault true;
    enableZshIntegration = lib.mkDefault true;
  };

  programs.direnv = {
    enable = lib.mkDefault true;
    enableZshIntegration = lib.mkDefault true;
    nix-direnv.enable = lib.mkDefault true;
  };

  programs.zoxide = {
    enable = lib.mkDefault true;
    enableZshIntegration = lib.mkDefault true;
  };

  programs.rofi = {
    enable = lib.mkDefault true;
    plugins = lib.mkDefault (
      with pkgs;
      [
        rofi-emoji
        rofi-games
      ]
    );
    # theme = "glue_pro_blue"; #good fallback theme that comes installed with rofi
    theme = lib.mkDefault "dracula-theme";
  };

  programs.delta = {
    enable = lib.mkDefault true;
    enableGitIntegration = lib.mkDefault true;
    options = {
      features = lib.mkDefault "dracula";
    };
  };

  programs.git = {
    enable = lib.mkDefault true;
    settings = {
      # :TODO: fix these
      # github.user = "$(cat ${config.sops.secrets.GITHUB_USER.path})";
      # user.name = "$(cat ${config.sops.secrets.GIT_NAME.path})";
      # user.email = "$(cat ${config.sops.secrets.GIT_EMAIL.path})";
      github.user = lib.mkDefault "dmille56";
      user.name = lib.mkDefault "Donovan M";
      # user.email = lib.mkDefault "donovanm256@gmail.com";
      user.email = lib.mkDefault "donovanm56@gmail.com";
      color = {
        ui = lib.mkDefault "always";
      };
      alias = {
        st = lib.mkDefault "status";
        ci = lib.mkDefault "commit";
        br = lib.mkDefault "branch";
        co = lib.mkDefault "checkout";
      };
      credential = {
        helper = lib.mkDefault "oauth";
      };
      url = {
        "ssh://git@bitbucket.org/" = {
          insteadOf = "https://bitbucket.org/";
        };
      };
    };
    signing.format = lib.mkDefault "openpgp";
  };

  programs.gh = {
    enable = lib.mkDefault true;
    extensions = lib.mkDefault [ pkgs.gh-dash ];
    gitCredentialHelper.enable = lib.mkDefault true;
  };

  programs.ssh = {
    enableDefaultConfig = false;
    enable = lib.mkDefault true;
    extraConfig = ''
      Match exec "test -f ~/.ssh/config.local"
        Include ~/.ssh/config.local
      Match all
    '';
    settings = {
      "*" = { };
      # "*" = {
      #   HostName = lib.mkDefault "73.140.10.210";
      #   Port = lib.mkDefault 50022;
      #   User = lib.mkDefault my-username;
      #   Compression = lib.mkDefault true;
      #   ForwardX11 = lib.mkDefault true;
      # };
      "${my-desktop-hostname}" = {
        HostName = lib.mkDefault "73.140.10.210";
        Port = lib.mkDefault 50022;
        User = lib.mkDefault my-username;
        Compression = lib.mkDefault true;
        ForwardX11 = lib.mkDefault true;
      };
    };
  };

  programs.tmux = {
    enable = lib.mkDefault true;
    clock24 = lib.mkDefault true;
    plugins = lib.mkDefault (
      with pkgs.tmuxPlugins;
      [
        sensible
        yank
        tmux-fzf
        jump
        sidebar
        fuzzback
        tmux-toggle-popup
        {
          plugin = dracula;
          extraConfig = ''
            set -g @dracula-show-battery false
            set -g @dracula-show-powerline true
            set -g @dracula-refresh-rate 10
          '';
        }
      ]
    );

    extraConfig = lib.mkDefault ''
      # Each session follows its newest client; after the last client leaves,
      # restore the local graphical login's display. Run asynchronously so the
      # helper can query this server, including when a client changes sessions.
      set-hook -g client-attached[90] 'run-shell -b "${tmuxDisplayEnv}/bin/tmux-display-env --socket #{q:socket_path} sync"'
      set-hook -g client-detached[90] 'run-shell -b "${tmuxDisplayEnv}/bin/tmux-display-env --socket #{q:socket_path} sync"'
      set-hook -g client-session-changed[90] 'run-shell -b "${tmuxDisplayEnv}/bin/tmux-display-env --socket #{q:socket_path} sync"'
      run-shell -b '${tmuxDisplayEnv}/bin/tmux-display-env --socket #{q:socket_path} sync'

      # A binding identifies the actual client even with multiple viewers;
      # a command typed into a shared pane cannot identify its input source.
      bind-key X run-shell '${tmuxDisplayEnv}/bin/tmux-display-env --socket #{q:socket_path} here #{q:session_id} --client-pid #{client_pid}'

      # Plugin options must be set before their scripts are sourced: both
      # tmux-urlview and tmux-fzf-links read these values while installing
      # their key bindings.
      set -g @urlview-key 'U'
      set-option -g @fzf-links-key a
      set-option -g @fzf-links-editor-open-cmd "tmux new-window -n 'nvim' ${pkgs.neovim}/bin/nvim +%line '%file'"
      set-option -g @fzf-links-python "${pkgs.python3}/bin/python3"

      # Home Manager loads plugins before extraConfig. Source urlview here,
      # after @urlview-key is set, because the plugin reads that option only
      # once when it installs its binding.
      run-shell '${pkgs.tmuxPlugins.urlview}/share/tmux-plugins/urlview/urlview.tmux'

      ${lib.optionalString (tmuxFzfLinks != null) "run-shell '${tmuxFzfLinks}/fzf-links.tmux'"}

      # Check the running server's options; both executables report "tmux".
      if-shell 'tmux -S "#{socket_path}" show-options -g animation-enable >/dev/null 2>&1' \
        'set -g animation-duration 150; set -g animation-pane-duration 150; set -g animation-easing smoothdamp'

      set -g @fuzzback-bind S

      # Preserve modifiers such as Ctrl-Tab even when the application does not
      # request extended keys. With "on", tmux can reduce Ctrl-Tab to plain Tab.
      set -s extended-keys always
      set -s extended-keys-format csi-u
      # Kitty needs extended input enabled on the terminal side as well.
      set -as terminal-features ',xterm-kitty:extkeys'

      # Forward Ctrl-Tab to Neovim for cycling tabs.
      bind-key -n C-Tab send-keys C-Tab

      unbind C-b
      set-option -g prefix C-a
      bind-key C-a send-prefix
      bind-key -T prefix A send-prefix
      bind-key r source-file ~/.config/tmux/tmux.conf \; display-message "tmux config reloaded"

      #map F5 to cycle to next window
      bind -n F5 next-window

      # Let herdr handle F6 in its pane; elsewhere use it to cycle panes.
      bind -n F6 if-shell -F '#{==:#{pane_current_command},herdr}' 'send-keys F6' 'select-pane -t :.+'

      set -g mouse on

      # Start windows and panes at 1, not 0
      set -g base-index 1
      setw -g pane-base-index 1

      # Make % (horizontal split) and " (vertical split) bindings split the window and cd to the current path
      bind % split-window -h -c "#{pane_current_path}"
      bind '"' split-window -v -c "#{pane_current_path}"

      # Open a popup, run sway-launcher-desktop inside it, and close when it exits
      unbind-key -T prefix p
      # bind-key -T prefix p display-popup -E -T "Launcher" -w 80% -h 60% -d "#{pane_current_path}" -- 'sway-launcher-desktop'
      bind-key  -T prefix p display-popup -E -w 80% -h 60% -- 'env SHELL="$HOME/.local/bin/sh-mute" sway-launcher-desktop'

      unbind-key -T prefix t
      bind-key -T prefix t display-popup -E -T "Clock" -w 80% -h 60% -d "#{pane_current_path}" -- 'clock-rs'

      unbind-key -T prefix g
      bind-key -T prefix g display-popup -E -T "Gitu" -w 90% -h 90% -d "#{pane_current_path}" -- 'direnv exec . gitu || gitu'

      unbind-key -T prefix G
      bind-key -T prefix G display-popup -E -T "Lazygit" -w 90% -h 90% -d "#{pane_current_path}" -- 'direnv exec . lazygit || lazygit'

      unbind-key -T prefix \\
      bind-key -T prefix \\ run "#{@popup-toggle} -Ed'##{pane_current_path}' -w85% -h85%"

      # :NOTE: the following is to make pi-emote work (https://github.com/cgxeiji/pi-emote)
      # Required — allow image sequences to pass through to the outer terminal
      set -g allow-passthrough on
      
      # Required — detect outer terminal when attaching from a different terminal
      set -ga update-environment TERM
      set -ga update-environment TERM_PROGRAM
      
      # Recommended — reduces flicker during animation
      set -sg escape-time 0
    '';
  };

  # :TODO: fix this to make zsh options all optional with lib.mkDefault
  programs.zsh = {
    enable = true;
    #autosuggestion.enable = true;

    initContent = ''
      if [ -e ~/.nix-profile/etc/profile.d/nix.sh ]; then . ~/.nix-profile/etc/profile.d/nix.sh; fi

      # Record the local desktop when opening a terminal, including before the
      # first graphical login after installing this configuration.
      if [[ -z "$TMUX" && -z "$SSH_CONNECTION" && "$DISPLAY" == :* ]]; then
        ${tmuxDisplayEnv}/bin/tmux-display-env save-local
      fi

      # A child process cannot change its parent shell's environment. Refresh
      # only display variables before commands in existing panes, leaving TERM
      # and unrelated shell exports alone.
      tmux-refresh-env() {
        [[ -n "$TMUX" ]] || return 0
        local display_env
        display_env="$(${tmuxDisplayEnv}/bin/tmux-display-env shell)" || return
        eval "$display_env"
      }
      autoload -Uz add-zsh-hook
      add-zsh-hook preexec tmux-refresh-env

      # pi-emote (tmux passthrough) uses `tmux show-environment TERM_PROGRAM` to detect
      # the *outer* terminal. Many terminal emulators leave TERM_PROGRAM unset.
      # Set it here only when we can confidently identify the emulator.
      if [ -n "$KITTY_WINDOW_ID" ] || [ "$TERM" = "xterm-kitty" ]; then
        export TERM_PROGRAM="kitty"
      fi

      source ${pkgs.zsh-syntax-highlighting}/share/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh
    '';

    oh-my-zsh = {
      enable = true;
      theme = "agnoster";
      plugins = [ "git" ];
    };

    shellAliases = {
      cls = "clear";
      r = "ranger";
      nv = "nvim";
      lg = "lazygit";
      e = "emacs";
    };

    plugins = [
      {
        name = "fzf-tab";
        src = pkgs.fetchFromGitHub {
          owner = "Aloxaf";
          repo = "fzf-tab";
          rev = "fac145167f7ec1861233c54de0c8900b09c650fe";
          sha256 = "1Ior+/9e+M+Fc1u0uq5HhknlGRS96q7tazhEE6rmx9Y=";
        };
      }
    ];

    localVariables = {
      ZSH_DISABLE_COMPFIX = "true"; # for syntax highlighting to work
    };
    # sessionVariables = { RIPGREP_CONFIG_PATH = "${my-home-dir}/.ripgreprc"; };
  };

  # :TODO: make neovim configuration optional with lib.mkDefault
  programs.neovim = {
    enable = true;
    withRuby = false;
    withPython3 = false;
    plugins = with pkgs.vimPlugins; [
      vim-nix
      vim-which-key
      direnv-vim
      dracula-vim
      vim-airline-themes
      nerdtree
      ctrlp-vim
      vim-airline
      nvim-lspconfig
      vim-easymotion
      telescope-nvim
      telescope-zoxide
      neogit
      popup-nvim
      golden-ratio
      lazygit-nvim
      smear-cursor-nvim
      neoscroll-nvim
      mini-nvim
      plenary-nvim
      yazi-nvim

      # orgmode plugins
      (nvim-treesitter.withPlugins (p: [
        p.markdown
        p.markdown_inline
        p.javascript
        p.typescript
        p.tsx
        p.lua
        p.luadoc
      ]))
      (pkgs.runCommand "tree-sitter-org-plugin"
        {
          pname = "tree-sitter-org-plugin";
        }
        ''
          mkdir -p $out/parser
          cp ${
            pkgs.tree-sitter.buildGrammar {
              language = "org";
              version = "1.0.0";
              src = pkgs.fetchFromGitHub {
                owner = "nvim-orgmode";
                repo = "tree-sitter-org";
                rev = "master";
                sha256 = "sha256-g5TZ3XTj6mUbshhJlfoKw0blr1u3qblW93cHqVucISM=";
              };
            }
          }/parser $out/parser/org.so
        ''
      )
      orgmode
      markdown-preview-nvim
      vim-be-good

      # completion
      cmp-nvim-lsp
      cmp-buffer
      cmp-path
      cmp-cmdline
      nvim-cmp
      cmp-vsnip
      vim-vsnip

      #ai
      codecompanion-nvim
    ];

    extraConfig = builtins.readFile "${my-dotfile-dir}/vim/nvim/hm-init.vim";
  };

  # :NOTE: services config starts here

  services.kdeconnect.enable = lib.mkDefault true;
  services.syncthing.enable = lib.mkDefault true;

  services.spotifyd = {
    enable = lib.mkDefault true;
    package = lib.mkDefault (
      pkgs.spotifyd.override {
        withPulseAudio = true;
        withMpris = true;
      }
    );
    settings.global = {
      username = lib.mkDefault "donovanm56";
      password_cmd = lib.mkDefault "pass spotify";
      backend = lib.mkDefault "pulseaudio";
      cache_path = lib.mkDefault "${my-home-dir}/.cache/spotifyd";
      max_cache_size = lib.mkDefault 2000000000;
      bitrate = lib.mkDefault 160;
    };
  };

  services.lorri = {
    enable = lib.mkDefault true;
    enableNotifications = lib.mkDefault true;
  };

  # :NOTE: secrets sops config starts here
  sops = {
    # :NOTE: generate key with age:
    # mkdir -p ~/.config/sops/age
    # age-keygen -o ~/.config/sops/age/keys.txt
    # to output the public key: age-keygen -y ~/.config/sops/age/keys.txt
    # change the yaml config at .sops.yaml (when need to update the age key)
    # to update the keys in the yaml config: sops updatekeys .sops.yaml
    age.keyFile = lib.mkDefault "${my-home-dir}/.config/sops/age/keys.txt"; # Path to your age key file
    # :NOTE:
    # to add/init a new secrets file:
    # sops secrets.yaml
    defaultSopsFile = lib.mkDefault ../../secrets.yaml; # default secrets file

    # :NOTE: need to add one of these entries for each secret added to the secrets file (so can be accessed in nix)
    # secrets.OPENAI_API_KEY.path = lib.mkDefault "${config.sops.defaultSymlinkPath}/OPENAI_API_KEY";
    # secrets.GOOGLE_API_KEY.path = lib.mkDefault "${config.sops.defaultSymlinkPath}/GOOGLE_API_KEY";
    # secrets.ANTHROPIC_API_KEY.path = lib.mkDefault "${config.sops.defaultSymlinkPath}/ANTHROPIC_API_KEY";
    # secrets.GIT_NAME.path = lib.mkDefault "${config.sops.defaultSymlinkPath}/GIT_NAME";
    # secrets.GIT_EMAIL.path = lib.mkDefault "${config.sops.defaultSymlinkPath}/GIT_EMAIL";
    # secrets.GITHUB_USER.path = lib.mkDefault "${config.sops.defaultSymlinkPath}/GITHUB_USER";
  };

  # :NOTE: GTK theming for GNOME
  # themes are fetched via home.file in common-home.nix to ~/.themes and ~/.local/share/icons
  # if these don't get picked up, add pkgs.dracula-theme / pkgs.papirus-icon-theme as packages
  gtk = {
    enable = lib.mkDefault true;
    theme = {
      name = lib.mkDefault "dracula";
    };
    iconTheme = {
      name = lib.mkDefault "candy-icons";
    };

    gtk4.theme.name = lib.mkDefault "dracula";
    gtk4.iconTheme.name = lib.mkDefault "candy-icons";
  };

  # :NOTE: setup theming for libadwaita (for nautilus)
  dconf.settings = {
    "org/gnome/desktop/interface" = {
      gtk-theme = lib.mkDefault "dracula";
      icon-theme = lib.mkDefault "candy-icons";
      color-scheme = lib.mkDefault "prefer-dark";
    };
    "org/gnome/nautilus/preferences" = {
      default-folder-viewer = lib.mkDefault "list-view";
    };
  };

  # :TODO: make KDE theming work appropriately
  home.file.".local/share/color-schemes/Dracula.colors".source =
    lib.mkDefault "${gtkDraculaRepo}/kde/color-schemes/Dracula.colors";
  home.file.".local/share/plasma/desktoptheme/dracula".source =
    lib.mkDefault "${gtkDraculaRepo}/kde/plasma/desktoptheme/Dracula";
  home.file.".local/share/plasma/look-and-feel/dracula".source =
    lib.mkDefault "${gtkDraculaRepo}/kde/plasma/look-and-feel/Dracula";

  home.file.".config/kdeglobals".text = lib.mkDefault ''
    [General]
    ColorScheme=Dracula

    [KDE]
    LookAndFeelPackage=dracula
  '';

  home.file.".config/plasmarc".text = lib.mkDefault ''
    [Theme]
    name=dracula
  '';

  qt = {
    enable = true;
    platformTheme.name = "gtk3";
  };

  # :NOTE: home file configuration starts here

  # Disable package.el activation before ~/.emacs loads the straight config.
  home.file.".emacs.d/early-init.el".source =
    lib.mkDefault ../../emacs-config/early-init.el;

  home.file.".local/bin/sh-mute" = {
    text = ''
      #!/usr/bin/env bash
      if [ "$1" = "-c" ]; then
        shift
        setsid -f bash -lc "$*" >/dev/null 2>&1 </dev/null &
        exit 0
      fi
      exec bash "$@"
    '';
    executable = true;
  };

  # # :TODO: implement this
  # home.file.".config/opencode/opencode.json".text = builtins.toJSON {
  #   plugin = [
  #     "opentmux"
  #   ];
  # };

  home.file.".config/kak/kakrc".text = lib.mkDefault ''
    colorscheme dracula
  '';

  home.file.".config/helix/config.toml".text = lib.mkDefault ''
    theme = "dracula"
  '';

  home.file.".config/alacritty/alacritty.toml".text = lib.mkDefault ''
    general.import = ["~/.config/alacritty/dracula.toml"]

    [font]
    size = 13.0

    [font.bold]
    family = "DejaVuSansM Nerd Font Mono"
    style = "Bold"

    [font.bold_italic]
    family = "DejaVuSansM Nerd Font Mono"
    style = "Bold Italic"

    [font.italic]
    family = "DejaVuSansM Nerd Font Mono"
    style = "Italic"

    [font.normal]
    family = "DejaVuSansM Nerd Font Mono"
    style = "Regular"

    [window]
    opacity = 0.85

    [colors]
    transparent_background_colors = true

    [keyboard]
    bindings = [
    { key = "+", mods = "Control", action = "IncreaseFontSize" },
    { key = "-", mods = "Control", action = "DecreaseFontSize" },
    { key = "Insert", mods = "Shift", action = "Paste" },
    # Preserve Ctrl-Tab modifiers through tmux, matching Kitty's bindings.
    { key = "Tab", mods = "Control", chars = "\u001b[9;5u" },
    { key = "Tab", mods = "Control|Shift", chars = "\u001b[9;6u" },
    ] 
  '';

  home.file.".config/wezterm/wezterm.lua".text = lib.mkDefault ''
    local wezterm = require 'wezterm'
    wezterm.log_info('Loaded my WezTerm config')
    local config = wezterm.config_builder()

    -- Match the Alacritty setup: Dracula colors, DejaVu Nerd Font, and 85% opacity.
    config.color_scheme = 'Dracula'
    config.font = wezterm.font_with_fallback({ 'DejaVuSansM Nerd Font Mono' })
    config.font_size = 13.0
    config.window_background_opacity = 0.85
    config.text_background_opacity = 0.85
    config.enable_tab_bar = false

    -- Render on the CPU, so WezTerm does not require GPU rendering.
    config.front_end = 'Software'

    config.keys = {
      { key = '+', mods = 'CTRL', action = wezterm.action.IncreaseFontSize },
      { key = '-', mods = 'CTRL', action = wezterm.action.DecreaseFontSize },
      { key = 'Insert', mods = 'SHIFT', action = wezterm.action.PasteFrom 'Clipboard' },
      { key = 'Tab', mods = 'CTRL', action = wezterm.action.SendString '\x1b[9;5u' },
      { key = 'Tab', mods = 'CTRL|SHIFT', action = wezterm.action.SendString '\x1b[9;6u' },
    }

    return config
  '';

  home.file.".config/kitty/kitty.conf".text = lib.mkDefault ''
    # Disable kitty's config file watcher; Home Manager writes config through
    # symlinks in the Nix store, which can trigger excessive watch usage.
    auto_reload_config -1

    include dracula.conf

    # Font (matches the Alacritty config in this repo)
    font_family "DejaVu Sans Mono"
    bold_font "DejaVu Sans Mono Bold"
    italic_font "DejaVu Sans Mono Italic"
    bold_italic_font "DejaVu Sans Mono Bold Italic"
    font_size 13.0

    # Window appearance
    background_opacity 0.85

    # Ctrl +/- to resize font
    map ctrl+equal change_font_size all +2.0
    map ctrl+plus change_font_size all +2.0
    map ctrl+minus change_font_size all -2.0

    # Match Alacritty: Shift+Insert pastes CLIPBOARD, not PRIMARY.
    map shift+insert paste_from_clipboard

    # Send distinct tab keys even when tmux does not negotiate Kitty's protocol.
    map ctrl+tab send_text all \x1b[9;5u
    map ctrl+shift+tab send_text all \x1b[9;6u
    map ctrl+shift+right next_tab

    enable_audio_bell no
  '';

  home.file.".config/spotifyd/spotifyd.conf".text = lib.mkDefault ''
    [global]
    username = "donovanm56"
    password_cmd = "pass spotify"
    backend = "pulseaudio"
    cache_path = "${my-home-dir}/.cache/spotifyd"
    max_cache_size = 2000000000
    bitrate = 160
  '';

  home.file.".config/spotify-player/app.toml".source =
    lib.mkDefault "${my-dotfile-dir}/.config/spotify-player/app.toml";

  home.file.".config/rofi-games/config.toml".text = lib.mkDefault ''
    [launchers.steam]
    extra_args = ["-silent"]
  '';

  home.file.".vimrc".source = lib.mkDefault "${my-dotfile-dir}/vim/vim/vimrc";
  # Merge the repo Xresources with module-generated resources (including XScreenSaver).
  xresources.extraConfig = lib.mkDefault (builtins.readFile "${my-dotfile-dir}/Xresources");
  home.file.".config/picom/picom.conf".source = lib.mkDefault "${my-dotfile-dir}/picom.conf";
  home.file.".xmobarrc".source = lib.mkDefault "${my-dotfile-dir}/xmobarrc-laptop";
  home.file.".config/jgmenu/jgmenurc".text = lib.mkDefault ''
    # Dracula palette
    font = Sans 10
    icon_size = 16
    menu_width = 260
    menu_padding = 8
    position_mode = pointer
    item_height = 30
    item_padding = 10
    arrow_width = 12
    separator_height = 2
    color_menu_bg = #282a36 100
    color_menu_border = #6272a4 100
    color_norm_bg = #282a36 100
    color_norm_fg = #f8f8f2 100
    color_sel_bg = #44475a 100
    color_sel_fg = #50fa7b 100
    color_sep_fg = #6272a4 100
    color_scroll_ind = #bd93f9 100
    csv_cmd = apps
  '';

  home.file.".config/jgmenu/append.csv".text = lib.mkDefault ''
    Run rofi,rofi -show run,utilities-terminal
  '';

  home.file.".config/polybar/config.ini".text = lib.mkDefault (''
    [colors]
    background = #282A36
    background-alt = #44475A
    foreground = #F8F8F2
    muted = #6272A4
    purple = #BD93F9
    cyan = #8BE9FD
    green = #50FA7B
    pink = #FF79C6
    yellow = #F1FA8C

    [bar/main]
    width = 100%
    height = 36
    bottom = true
    offset-y = 0
    fixed-center = true
    background = ''${colors.background}
    foreground = ''${colors.foreground}
    line-size = 2
    border-size = 0
    padding-left = 2
    padding-right = 2
    module-margin = 1
    separator = " | "
    separator-foreground = ''${colors.muted}
    font-0 = DejaVu Sans Mono:size=13;2
    font-1 = DejaVuSansM Nerd Font Mono:size=16;2
    modules-left = xworkspaces
    modules-center = xwindow
    modules-right = ${lib.optionalString polybarHasBattery "battery "}cpu memory swap date tray
    override-redirect = false

    [module/xworkspaces]
    type = internal/xworkspaces
    pin-workspaces = false
    group-by-monitor = false
    enable-click = true
    enable-scroll = true
    icon-0 = Workspace 1;1:web
    icon-1 = Workspace 2;2:vid
    icon-2 = Workspace 3;3:game
    icon-3 = Workspace 4;4:mus
    icon-4 = 5;5
    icon-5 = 6;6
    icon-6 = 7;7
    icon-7 = 8:term;8:term
    icon-8 = 9:dev;9:dev
    icon-9 = NSP;NSP
    icon-10 = 1:web;1:web
    icon-11 = 2:vid;2:vid
    icon-12 = 3:game;3:game
    icon-13 = 4:mus;4:mus
    label-active = %icon%
    label-active-foreground = ''${colors.background}
    label-active-background = ''${colors.purple}
    label-active-padding = 1
    label-occupied = %icon%
    label-occupied-foreground = ''${colors.cyan}
    label-occupied-padding = 1
    label-urgent = %icon%
    label-urgent-foreground = ''${colors.background}
    label-urgent-background = ''${colors.pink}
    label-urgent-padding = 1
    label-empty = %icon%
    label-empty-foreground = ''${colors.muted}
    label-empty-padding = 1

    [module/xwindow]
    type = internal/xwindow
    label = %title:0:45:…%
    label-foreground = ''${colors.foreground}

    [module/cpu]
    type = internal/cpu
    interval = 2
    label =  %percentage:3%%
    label-foreground = ''${colors.purple}

    [module/memory]
    type = internal/memory
    interval = 5
    label =  %percentage_used:3%%
    label-foreground = ''${colors.cyan}

    [module/swap]
    type = internal/memory
    interval = 5
    label =  %percentage_swap_used:3%%
    label-foreground = ''${colors.green}

    [module/date]
    type = internal/date
    interval = 30
    date = %a %b %d
    time = %H:%M
    date-alt = %a %b %d %Y
    time-alt = %H:%M
    label = %date% %time%
    label-foreground = ''${colors.pink}

    [module/tray]
    type = internal/tray
    format = <tray>
    tray-spacing = 8pt
  '' + lib.optionalString polybarHasBattery ''

    [module/battery]
    type = custom/script
    exec = ${polybarBattery}/bin/polybar-battery
    interval = 5
    label = %output%
  '');
  home.file.".xmonad/xmonad.hs".source = lib.mkDefault "${my-dotfile-dir}/.xmonad/xmonad.hs";
  home.file.".xmonad/lib/MyTheme.hs".source = lib.mkDefault "${my-dotfile-dir}/.xmonad/MyTheme.hs";

  # :NOTE: xmonad re-execs the compiled config binary (~/.xmonad/xmonad-x86_64-linux)
  # and relies on mtime heuristics to decide when to recompile. Those hints are
  # unreliable across HM-managed symlink swaps, so on login it can fail with
  # "executeFile: does not exist" and the session hangs with no window manager.
  # Force a rebuild whenever the HM-written config source (resolved store path)
  # differs from what the current binary was built from.
  home.activation.rebuildXmonad = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    set -eu
    src="$(readlink -f "${config.home.homeDirectory}/.xmonad/xmonad.hs")"
    marker="${xmonadBuiltFromMarker}"
    if [ ! -x "${xmonadCompiledBin}" ] || [ "$(cat "$marker" 2>/dev/null || true)" != "$src" ]; then
      cd "${xmonadHomeDir}"
      ${xmonadGhc}/bin/ghc --make xmonad.hs -i -ilib -fforce-recomp -main-is main -v0 \
        -outputdir "${xmonadHomeDir}/build-x86_64-linux" \
        -o "${xmonadCompiledBin}"
      printf '%s\n' "$src" > "$marker"
    fi
  '';

  home.file.".ghci".source = lib.mkDefault "${my-dotfile-dir}/.ghci";
  home.file.".ripgreprc".source = lib.mkDefault "${my-dotfile-dir}/.ripgreprc";
  home.file.".visidatarc".text = ''
    def syscopy_rows_no_header(sheet, rows):
        lines = []
        for row in rows:
            values = [c.getFullDisplayValue(row) for c in sheet.visibleCols]
            lines.append('\t'.join(values))
        sheet.syscopyValue('\n'.join(lines))

    Sheet.addCommand(
        'Alt+y',
        'syscopy-row-no-header',
        'syscopy_rows_no_header(sheet, [sheet.cursorRow])',
        'copy current row values without column headers',
    )
    Sheet.addCommand(
        'gAlt+y',
        'syscopy-selected-rows-no-header',
        'syscopy_rows_no_header(sheet, sheet.selectedRows)',
        'copy selected row values without column headers',
    )
  '';
  home.file.".config/mpv/mpv.conf".source = lib.mkDefault "${my-dotfile-dir}/mpv.conf";
  home.file.".config/ytfzf/conf.sh".source = lib.mkDefault "${my-dotfile-dir}/ytfzf-conf.sh";
  home.file.".config/termonad/termonad.hs".source =
    lib.mkDefault "${my-dotfile-dir}/.termonad/termonad.hs";
  home.file.".config/redshift.conf".source = lib.mkDefault "${my-dotfile-dir}/redshift.conf";
  
  home.file.".config/gitu/config.toml".text = lib.mkDefault ''
    [general]
    # Keep the editable sections near the top of the status screen.
    collapsed_sections = ["recent_commits", "untracked", "stashes"]
  '';

  home.file.".config/opencode/opencode.jsonc".text = builtins.toJSON {
    plugin = [
      "open-plan-annotator@latest"
    ];
    permission.skill = {
      "plannotator-annotate" = "allow";
      "plannotator-last" = "allow";
      "plannotator-review" = "allow";
      "tuicr-review" = "allow";
    };
    tools = {
      websearch = true;
      codesearch = true;
    };
    mcp.servers = {
      self-driving-resume = {
        type = "remote";
        url = "http://localhost:8000/mcp";
        enabled = true;
        oauth = false;
      };
      playwright = {
        type = "local";
        command = [
          "${pkgs.playwright-mcp}/bin/playwright-mcp"
          "--cdp-endpoint" "http://127.0.0.1:9222"
          "--output-dir" "/tmp/playwright-mcp"
          "--output-max-size" "157286400"
        ];
        # Prevent the Nix wrapper from forcing a temporary context over CDP.
        environment = {
          PLAYWRIGHT_MCP_USER_DATA_DIR = "${config.home.homeDirectory}/.local/share/chromium-playwright";
          PLAYWRIGHT_MCP_ISOLATED = "false";
        };
      };
      android = {
        type = "local";
        command = [ "${pkgs.callPackage ../../nix/scrcpy-mcp.nix {}}/bin/scrcpy-mcp" ];
        enabled = true;
      };
      blender = {
        type = "local";
        command = [ blenderMcpCommand ];
        disabled = false;
      };
      comfy-local = {
        type = "local";
        command = [ "${comfyMcpCommand}" ];
        disabled = false;
      };
      godot = {
        type = "local";
        command = [ godotMcpCommand ];
        environment = godotMcpEnv;
        enabled = true;
      };
    };
  };

  home.file.".config/herdr/config.toml" = {
    source = ./herdr-config.toml;
  };

  # Cline CLI MCP configuration. Keep these server definitions aligned with
  # OpenCode and Pi; Cline's VS Code extension can import them through its UI.
  home.file.".cline/data/settings/cline_mcp_settings.json".text = builtins.toJSON {
    mcpServers = {
      self-driving-resume = {
        url = "http://localhost:8000/mcp";
        type = "streamableHttp";
        disabled = false;
      };
      playwright = {
        command = "${pkgs.playwright-mcp}/bin/playwright-mcp";
        args = [
          "--cdp-endpoint" "http://127.0.0.1:9222"
          "--output-dir" "/tmp/playwright-mcp"
          "--output-max-size" "157286400"
        ];
        env = {
          PLAYWRIGHT_MCP_USER_DATA_DIR = "${config.home.homeDirectory}/.local/share/chromium-playwright";
          PLAYWRIGHT_MCP_ISOLATED = "false";
        };
        disabled = false;
      };
      android = {
        command = "${pkgs.callPackage ../../nix/scrcpy-mcp.nix {}}/bin/scrcpy-mcp";
        disabled = false;
      };
      blender = {
        command = blenderMcpCommand;
        disabled = false;
      };
      comfy-local = {
        command = "${comfyMcpCommand}";
        disabled = false;
      };
      godot = {
        command = godotMcpCommand;
        env = godotMcpEnv;
        disabled = false;
      };
    };
  };

  # Goose CLI shares the global Agent Skills directory at ~/.agents/skills.
  # Keep its MCP endpoints aligned with the OpenCode and Pi configurations.
  # Goose currently errors while reading a Home Manager managed symlink here,
  # so materialize the generated config as a regular file during activation.
  home.file.".config/goose/config.yaml".enable = false;
  home.activation.removeGooseConfigLink = lib.hm.dag.entryBefore [ "checkLinkTargets" ] ''
    goose_config="${config.home.homeDirectory}/.config/goose/config.yaml"
    if [ -L "$goose_config" ]; then
      rm "$goose_config"
    fi
  '';
  home.activation.installGooseConfig = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    goose_config="${config.home.homeDirectory}/.config/goose/config.yaml"
    install -D -m 0644 "${gooseConfig}" "$goose_config"
  '';

  home.file.".pi/agent/mcp.json".text = builtins.toJSON {
    mcpServers = {
      self-driving-resume = {
        url = "http://localhost:8000/mcp";
      };
      playwright = {
        command = "${pkgs.playwright-mcp}/bin/playwright-mcp";
        # Prevent the Nix wrapper from forcing a temporary context over CDP.
        env = {
          PLAYWRIGHT_MCP_USER_DATA_DIR = "${config.home.homeDirectory}/.local/share/chromium-playwright";
          PLAYWRIGHT_MCP_ISOLATED = "false";
        };
        args = [
          "--cdp-endpoint" "http://127.0.0.1:9222"
          "--output-dir" "/tmp/playwright-mcp"
          "--output-max-size" "157286400"
        ];
        description = "Browser automation with Playwright";
      };
      android = {
        command = "${pkgs.callPackage ../../nix/scrcpy-mcp.nix {}}/bin/scrcpy-mcp";
        description = "Android device control via ADB and scrcpy";
      };
      blender = {
        command = blenderMcpCommand;
        description = "Control and inspect a running Blender session";
      };
      comfy-local = {
        command = "${comfyMcpCommand}";
        description = "Run saved workflows on local ComfyUI";
      };
      godot = {
        command = godotMcpCommand;
        env = godotMcpEnv;
        description = "Control the Godot editor and projects";
      };
    };
  };

  # programs.bluePrinceParlorSolverSkill = {
  #   enable = true;
  #   installFor = [
  #     # "claude"
  #     # "opencode"
  #     # "pi"
  #     "agents"
  #   ];
  # };
  
  # home.file.".config/rtk/config.toml".text = ''
  #   [hooks]
  #   exclude_commands = ["npm run lint" "npm run lint-fix"] # skip rewrite for this
  # '';

  home.file.".config/rofi/themes/dracula-theme.rasi".text = lib.mkDefault (
    builtins.readFile (
      builtins.fetchurl {
        url = "https://raw.githubusercontent.com/dracula/rofi/48a024639fbf25e3237766f0dcef4af75a2df908/theme/config1.rasi";
        sha256 = "52f26dd7c44bb919a7a604d71bea26df5e52bd2188f9804e103fc002239bc99a";
      }
    )
  );

  home.file.".config/rofi/themes/dracula-theme-2.rasi".text = lib.mkDefault (
    builtins.readFile (
      builtins.fetchurl {
        url = "https://raw.githubusercontent.com/dracula/rofi/48a024639fbf25e3237766f0dcef4af75a2df908/theme/config2.rasi";
        sha256 = "68010556ad7b351b63b6d061f5c4b7c8feb9d9b32687bf0530b105a86634766c";
      }
    )
  );

  home.file.".config/rofi/themes/games-default.rasi".text = lib.mkDefault (
    builtins.readFile (
      builtins.fetchurl {
        url = "https://raw.githubusercontent.com/Rolv-Apneseth/rofi-games/17e53726e8f81f6bbe15b4dd66329f869409f4c6/themes/games-default.rasi";
        sha256 = "sha256:0w3cyp7v102n5pdmngz1rhzh86rrc120gfxzxv3h86vs1ch2zli2";
      }
    )
  );

  home.file.".config/rofi/themes/games-smaller.rasi".text = lib.mkDefault (
    builtins.readFile (
      builtins.fetchurl {
        url = "https://raw.githubusercontent.com/Rolv-Apneseth/rofi-games/17e53726e8f81f6bbe15b4dd66329f869409f4c6/themes/games-smaller.rasi";
        sha256 = "sha256:1105kf4q9flrdpcf0mzzav6h8m2maj9yfrm9avzwkdfcddax6i7s";
      }
    )
  );

  home.file.".config/kak/colors/dracula.kak".text = lib.mkDefault (
    builtins.readFile (
      builtins.fetchurl {
        url = "https://raw.githubusercontent.com/dracula/kakoune/master/colors/dracula.kak";
        sha256 = "57e11ca24375df2a02541a44670d4a48cf90ce179f4eecfc0f5ba005c2c03a02";
      }
    )
  );

  home.file.".themes/dracula".source = lib.mkDefault (
    builtins.fetchGit {
      url = "https://github.com/dracula/gtk";
      rev = "f3c876d8c97f9bb504c98592a8d96770e70585bb";
    }
  );

  home.file.".themes/sweet".source = lib.mkDefault (
    builtins.fetchTarball {
      url = "https://github.com/EliverLara/Sweet/releases/download/v6.0/Sweet.tar.xz";
      sha256 = "sha256:012nc14vz31zq34pg5nv2ybzryhqpf6x0jh022nvgyhrf9q1zrn9";
    }
  );

  home.file.".themes/sweet-dark".source = lib.mkDefault (
    builtins.fetchTarball {
      url = "https://github.com/EliverLara/Sweet/releases/download/v6.0/Sweet-Dark.tar.xz";
      sha256 = "sha256:1j67jwpab7f13rgcxmzqqvjixp5j8mdpv6vpsf2ajnh5yyxzqxvj";
    }
  );

  home.file.".local/share/icons/candy-icons".source = lib.mkDefault (
    builtins.fetchGit {
      url = "https://github.com/EliverLara/candy-icons";
      rev = "83512fbcadcb7e1015ebbe1729a1894946b021be";
    }
  );

  home.file.".local/share/icons/Sweet-Purple" = {
    source = lib.mkDefault "${sweetIconsRepo}/Sweet-Purple";
    recursive = lib.mkDefault true;
  };

  home.file.".local/share/icons/Sweet-Rainbow" = {
    source = lib.mkDefault "${sweetIconsRepo}/Sweet-Rainbow";
    recursive = lib.mkDefault true;
  };

  home.file.".local/share/xfce4/terminal/colorschemes/Dracula.theme".source = lib.mkDefault (
    builtins.fetchurl {
      url = "https://raw.githubusercontent.com/dracula/xfce4-terminal/refs/heads/master/Dracula.theme";
    }
  );

  # :TODO: fix this
  home.file.".config/clock-rs/conf.toml".text = lib.mkDefault ''
    [general]
    color = "#BD93F9"
    interval = 250
    blink = true
    bold = true

    [position]
    horizontal = "center"
    vertical = "center"

    [date]
    fmt = "%A, %B %d, %Y"
    use_12h = true
    utc = false
    hide_seconds = true
  '';

  home.file.".config/lazygit/theme/lazygit".source = lib.mkDefault (
    builtins.fetchGit {
      url = "https://github.com/catppuccin/lazygit";
      rev = "a544cef9a18c3a94e0344281e0ddcf99a18a8ede";
    }
  );
  home.file.".config/lazygit/config.yml".text = lib.mkDefault "";

  home.file.".config/alacritty/dracula.toml".text = lib.mkDefault (
    builtins.readFile (
      builtins.fetchurl {
        url = "https://raw.githubusercontent.com/dracula/alacritty/master/dracula.toml";
        sha256 = "e9de3a792548c8112168c1dd18b5651d1ebee2893975cda4ccd9c4c0430c87b8";
      }
    )
  );
  
  home.file.".config/kitty/dracula.conf".text = lib.mkDefault (
    builtins.readFile (
      builtins.fetchurl {
        url = "https://raw.githubusercontent.com/dracula/kitty/refs/heads/master/dracula.conf";
        sha256 = "sha256:139irq012z2yaxabmx9xn352knj1316qlyzn27lnfx5y9izkygri";
      }
    )
  );

  home.file."piper/models/en_US-lessac-high.onnx".source = lib.mkDefault (
    builtins.fetchurl {
      url = "https://huggingface.co/rhasspy/piper-voices/resolve/main/en/en_US/lessac/high/en_US-lessac-high.onnx?download=true";
      sha256 = "4cabf7c3a638017137f34a1516522032d4fe3f38228a843cc9b764ddcbcd9e09";
    }
  );

  home.file."piper/models/en_US-lessac-high.onnx.json".text = lib.mkDefault (
    builtins.readFile (
      builtins.fetchurl {
        url = "https://huggingface.co/rhasspy/piper-voices/raw/main/en/en_US/lessac/high/en_US-lessac-high.onnx.json";
        sha256 = "0bs1j8d97v6bsvfp82h50a23kckz1scfvf312ny5gwjrk1yvjhnv";
      }
    )
  );
  
  home.file."piper/models/en_GB-alan-medium.onnx".source = lib.mkDefault (
    builtins.fetchurl {
      url = "https://huggingface.co/rhasspy/piper-voices/resolve/main/en/en_GB/alan/medium/en_GB-alan-medium.onnx";
      sha256 = "sha256:0c1kklrmd7p05gvas8ln68h02jyd6qkzq7hzh1iff192jdl9cc0a";
    }
  );

  home.file."piper/models/en_GB-alan-medium.onnx.json".source = lib.mkDefault (
    builtins.fetchurl {
      url = "https://huggingface.co/rhasspy/piper-voices/resolve/main/en/en_GB/alan/medium/en_GB-alan-medium.onnx.json";
      sha256 = "sha256:07lcxr9fgj5mvs1b2rd3k1lrlcbz534dqd9vq3kh0p49wljd3w60";
    }
  );
  
  home.file."piper/models/en_GB-alan-low.onnx".source = lib.mkDefault (
    builtins.fetchurl {
      url = "https://huggingface.co/rhasspy/piper-voices/resolve/main/en/en_GB/alan/low/en_GB-alan-low.onnx";
      sha256 = "sha256:1pjxpz5f5qs1qgw36vrxbyqnycxvba7x08z87lhfsaqaca20bxm1"; # :TODO:
    }
  );

  home.file."piper/models/en_GB-alan-low.onnx.json".source = lib.mkDefault (
    builtins.fetchurl {
      url = "https://huggingface.co/rhasspy/piper-voices/resolve/main/en/en_GB/alan/low/en_GB-alan-low.onnx.json";
      sha256 = "sha256:0zk38i5qswb071ra1z01hmizlac4irw1wjnfa7305qbc9g04q5n8"; # :TODO:
    }
  );

  home.file.".local/share/kokoro-tts/kokoro-v1.0.onnx".source =
    lib.mkDefault "${kokoroModels}/share/kokoro-tts/kokoro-v1.0.onnx";

  home.file.".local/share/kokoro-tts/voices-v1.0.bin".source =
    lib.mkDefault "${kokoroModels}/share/kokoro-tts/voices-v1.0.bin";

  home.file.".PowershellEditorServices".source = lib.mkDefault (
    pkgs.fetchzip {
      url = "https://github.com/PowerShell/PowerShellEditorServices/releases/download/v3.20.0/PowerShellEditorServices.zip";
      sha256 = "XzyspX6U9FWglDA8VIZE4JamGsFvARQX7iCcQ/blbUE=";
      stripRoot = false;
    }
  );

  # :NOTE: this sets the desktop wallpaper
  home.file.".background-image".source = lib.mkDefault my-default-background-image;

  # :NOTE: use image profile picture (for display manager)
  home.file.".face".source = lib.mkDefault ../../img/dracula-profile.png;

  home.file.".agents/skills/jobspy/SKILL.md".source = pkgs.jobspy-skill + "/SKILL.md";

  # :NOTE: home environment variables config starts here
  home.sessionVariables = {
    # OPENAI_API_KEY = lib.mkDefault "$(cat ${config.sops.secrets.OPENAI_API_KEY.path})";
    # GOOGLE_API_KEY = lib.mkDefault "$(cat ${config.sops.secrets.GOOGLE_API_KEY.path})";
    # ANTHROPIC_API_KEY = lib.mkDefault "$(cat ${config.sops.secrets.ANTHROPIC_API_KEY.path})";
    OPENAI_API_KEY = lib.mkDefault "$(cat /run/secrets/OPENAI_API_KEY)";
    GOOGLE_API_KEY = lib.mkDefault "$(cat /run/secrets/GOOGLE_API_KEY)";
    GEMINI_API_KEY = lib.mkDefault "$(cat /run/secrets/GOOGLE_API_KEY)";
    ANTHROPIC_API_KEY = lib.mkDefault "$(cat /run/secrets/ANTHROPIC_API_KEY)";
    OPENROUTER_API_KEY = lib.mkDefault "$(cat /run/secrets/OPENROUTER_API_KEY)";
    GOOSE_CLI_SHOW_COST = lib.mkDefault "true";
    OPENAI_API_MODEL = lib.mkDefault "gpt-6-luna";
    AIDER_MODEL = lib.mkDefault "gpt-6-luna";
    AIDER_GIT_COMMIT_VERIFY = lib.mkDefault "true";
    OLLAMA_CONTEXT_LENGTH = lib.mkDefault "64000";
    RIPGREP_CONFIG_PATH = lib.mkDefault "${my-home-dir}/.ripgreprc";
    LG_CONFIG_FILE = lib.mkDefault "${my-home-dir}/.config/lazygit/config.yml,${my-home-dir}/.config/lazygit/theme/lazygit/themes-mergable/mocha/blue.yml";
    BROWSER = lib.mkDefault "${pkgs.firefox-bin}/bin/firefox";
    TERMINAL_EMULATOR = lib.mkDefault "${pkgs.alacritty}/bin/alacritty";
    TERMINAL = lib.mkDefault "${pkgs.alacritty}/bin/alacritty";


    PAGER = lib.mkDefault "less";
    EDITOR = lib.mkDefault "nvim";
    VISUAL = lib.mkDefault "neovide";
    NIXPKGS_ALLOW_UNFREE = lib.mkDefault "1";
    MY_MACHINE_ID = lib.mkDefault "none";
    MY_CONFIG_BAR = lib.mkDefault "polybar";
  };

}

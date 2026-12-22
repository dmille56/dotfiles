{
  pkgs,
  config,
  lib,
  ...
}:
let
  constants = import ./common-constants.nix;
  piNpmPrefix = "${config.home.homeDirectory}/.local/share/npm-global";
  piAgentNpmPrefix = "${config.home.homeDirectory}/.pi/agent/npm/node_modules";
  npmUserConfig = "${config.xdg.configHome}/npm/npmrc";

  piPackages = [
    "npm:@mariozechner/pi-tui"
    "npm:@sting8k/pi-vcc"
    "npm:@ifi/pi-plan"
    "npm:@open-plan-annotator/pi-extension"
    "npm:pi-permission-system"
    "npm:pi-aliases"
    "npm:pi-generate-commit-message"
    "npm:pi-tool-display"
    "npm:pi-web-access"
    "npm:@juicesharp/rpiv-ask-user-question"
    "npm:@juicesharp/rpiv-todo"
    "npm:pi-rtk-optimizer"
    # Fork of npm:pi-session-timer. Upstream 1.0.0 drew a widget below the
    # editor that repainted every second, which broke Collie's send
    # verification (it reads the input box and the rows under it, so sends to
    # pi were refused as "unconfirmed"). Upstream 1.0.1 stopped rendering on
    # its own and only publishes the line to globalThis for the author's
    # companion extension; this fork renders via ctx.ui.setStatus() into the
    # existing footer row (and still publishes the global), so it works
    # standalone and stays compatible with screen-reading tools.
    "git:github.com/dmille56/pi-session-timer"
    "git:github.com/cgxeiji/pi-emote"
    "git:github.com/dmille56/openvibes"
    "git:github.com/dmille56/pi-piper-tts"
  ];

  piWrapped = pkgs.writeShellApplication {
    name = "pi";
    runtimeInputs = [ pkgs.jq ];
    text = ''
      export PI_OFFLINE=1
      export npm_config_prefix="${piNpmPrefix}"
      export npm_config_userconfig="${npmUserConfig}"

      # Cover the largest configured output limit (5,120 tokens) with a small
      # margin while using Pi's default recent-context setting.
      pi_settings="${config.home.homeDirectory}/.pi/agent/settings.json"
      mkdir -p "$(dirname "$pi_settings")"
      if [ ! -f "$pi_settings" ]; then
        printf '{}\n' > "$pi_settings"
      fi
      pi_settings_tmp="$(mktemp "''${pi_settings}.XXXXXX")"
      if jq '(.compaction = ((.compaction // {}) + {
        enabled: true,
        reserveTokens: 6000
      })) | del(.compaction.keepRecentTokens)' "$pi_settings" > "$pi_settings_tmp"; then
        mv "$pi_settings_tmp" "$pi_settings"
      else
        rm -f "$pi_settings_tmp"
        echo "pi: unable to configure automatic compaction in $pi_settings" >&2
        exit 1
      fi

      # @ifi/pi-shared-qna's createRequire fallback cannot load this ESM
      # package in Pi's compiled Bun runtime. Use Pi's working static import.
      pi_tui_loader="${piAgentNpmPrefix}/@ifi/pi-shared-qna/pi-tui-loader.ts"
      if [ -f "$pi_tui_loader" ]; then
        ${pkgs.perl}/bin/perl -0pi -e '
          s|import \{ createRequire \} from "node:module";|import * as piTui from "\@mariozechner/pi-tui";|;
          s|export function requirePiTuiModule\(options: PiTuiLoaderOptions = \{\}\): unknown \{.*?\n\}|export function requirePiTuiModule(options: PiTuiLoaderOptions = {}): unknown {\n\treturn piTui;\n}|s;
        ' "$pi_tui_loader"
      fi

      open_plan_extension="${piAgentNpmPrefix}/@open-plan-annotator/pi-extension"
      open_plan_shared="${piAgentNpmPrefix}/open-plan-annotator/shared"
      open_plan_typebox="${piAgentNpmPrefix}/typebox"
      if [ -f "$open_plan_extension/extensions/index.js" ] && [ -d "$open_plan_shared" ] && [ -d "$open_plan_typebox" ]; then
        mkdir -p "$open_plan_extension/shared" "$open_plan_extension/node_modules/typebox"
        cp -f "$open_plan_shared"/*.mjs "$open_plan_extension/shared/"
        cp -a "$open_plan_typebox/." "$open_plan_extension/node_modules/typebox/"
        ${pkgs.perl}/bin/perl -0pi -e 's|from "typebox";|from "../node_modules/typebox/build/index.mjs";|' "$open_plan_extension/shared/piExtension.mjs"
        ${pkgs.perl}/bin/perl -0pi -e 's|return await import\("\.\./\.\./\.\./shared/piExtension\.mjs"\);|return await import("../shared/piExtension.mjs");|' "$open_plan_extension/extensions/index.js"
      fi

      exec ${pkgs.llm-agents.pi}/bin/pi "$@"
    '';
  };

  piInstallPackages = pkgs.writeShellApplication {
    name = "pi-install-packages";
    runtimeInputs = [ pkgs.jq ];
    text = ''
      set -eu
      mkdir -p "${piNpmPrefix}"

      for pkg in ${lib.concatStringsSep " " piPackages}; do
        case "$pkg" in
          npm:*)
            pkg_name="''${pkg#npm:}"
            # The install-dir check needs the bare package name, so strip a
            # pinned @version suffix; a leading @scope must survive
            # (@scope/name and @scope/name@1.2.3).
            pkg_dir="$pkg_name"
            pinned_version=""
            case "$pkg_name" in
              *@*)
                bare_name="''${pkg_name%@*}"
                if [ -n "$bare_name" ]; then
                  pkg_dir="$bare_name"
                  pinned_version="''${pkg_name##*@}"
                fi
                ;;
            esac
            ;;
          *) pkg_name="$pkg"; pkg_dir="$pkg"; pinned_version="" ;;
        esac

        # Pi loads npm packages from its own managed directory
        # (~/.pi/agent/npm/node_modules), not the global npm prefix, so the
        # installed-version check must read from there.
        pkg_install_dir="${piAgentNpmPrefix}/$pkg_dir"
        needs_install=0
        if [ ! -d "$pkg_install_dir" ]; then
          needs_install=1
        elif [ -n "$pinned_version" ]; then
          # An existing directory is not enough for a pinned spec: a stale or
          # incompatible version left over from an unpinned install would be
          # kept forever, so reinstall on mismatch.
          installed_version="$(jq -r '.version // empty' "$pkg_install_dir/package.json" 2>/dev/null || true)"
          [ "$installed_version" = "$pinned_version" ] || needs_install=1
        fi

        if [ "$needs_install" = 1 ]; then
          PATH="${pkgs.git}/bin:${pkgs.nodejs}/bin:$PATH" \
            npm_config_prefix="${piNpmPrefix}" \
            npm_config_userconfig="${npmUserConfig}" \
            ${piWrapped}/bin/pi install "$pkg"

          if [ "$pkg_name" = "pi-web-access" ]; then
            pi_web_access_index="${piNpmPrefix}/lib/node_modules/pi-web-access/index.ts"
            if [ -f "$pi_web_access_index" ] && grep -q '@earendil-works/pi-ai/compat' "$pi_web_access_index"; then
              perl -0pi -e 's|from "@earendil-works/pi-ai/compat"|from "@earendil-works/pi-ai/base"|g' "$pi_web_access_index"
            fi
          fi
        fi
      done
    '';
  };

  testPiEmotesRepo = builtins.fetchGit {
    url = "https://github.com/dmille56/test-pi-emotes";
    rev = "900cf8e4a32e23247576fe8627da18bbaa5ba28f";
  };
in
with constants;
{
  home.packages = [
    piWrapped
    piInstallPackages
  ];

  # programs.npm.enable = true;
  home.sessionPath = [ "${piNpmPrefix}/bin" ];
  home.sessionVariables = {
    npm_config_prefix = lib.mkDefault piNpmPrefix;
    npm_config_userconfig = lib.mkDefault npmUserConfig;
    PI_PERMISSION_SYSTEM_CONFIG_PATH = lib.mkDefault "${config.home.homeDirectory}/.pi/agent/extensions/pi-permission-system/config.json";
    PI_PERMISSION_SYSTEM_LOGS_DIR = lib.mkDefault "${config.home.homeDirectory}/.pi/agent/extensions/pi-permission-system/logs";
  };

  home.activation.ensureNpmUserConfig = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    set -eu
    umask 077
    mkdir -p "${config.xdg.configHome}/npm"
    if [ ! -e "${npmUserConfig}" ]; then
      : > "${npmUserConfig}"
    fi
  '';

  home.file.".npmrc".source = config.lib.file.mkOutOfStoreSymlink npmUserConfig;
  home.file.".pi/agent/themes/dracula.json".text = lib.mkDefault (
    builtins.readFile (
      builtins.fetchurl {
        url = "https://raw.githubusercontent.com/dracula/pi-coding-agent/refs/heads/main/dracula.json";
        sha256 = "sha256:0whkxzj0rn4abj0dqvzhnykz69f7a0xmlswdxxrfiraddwnm8a34";
      }
    )
  );

  home.file.".pi/agent/AGENTS.md".text = ''
    When modifying files, always use the built-in read/write/edit tools. Avoid bash for file modifications and do not use sed/awk/nl | sed pipelines for editing/reading.
  '';

  home.file.".pi/agent/pi-permissions.jsonc".text = builtins.toJSON {
    defaultPolicy = {
      tools = "ask";
      bash = "ask";
      mcp = "ask";
      skills = "ask";
      special = "ask";
    };
    tools = {
      read = "allow";
      ls = "allow";
      grep = "allow";
      find = "allow";
      write = "allow";
      edit = "allow";
      set_plan = "allow";
      request_user_input = "allow";
      steer_task_agent = "allow";
      task_agents = "allow";
      annotate_plan = "ask";
      web_search = "allow";
      fetch_content = "allow";
      get_search_content = "allow";
      code_search = "allow";
      ask_user = "allow";
      ask_user_question = "allow";
      todo = "allow";
      # mcp__playwright__browser_navigate = "allow";
      mcp__playwright__browser_snapshot = "allow";
      mcp__playwright__browser_find = "allow";
      mcp__playwright__browser_wait_for = "allow";
      mcp__playwright__browser_take_screenshot = "allow";
    };
    mcp = {
      # Permit tool discovery and calls only for these configured MCP servers.
      mcp_list = "allow";
      "playwright:*" = "allow";
      "self-driving-resume:*" = "allow";
    };
    bash = {
      "*/bin/plannotator-agent --tuicr-review*" = "allow";
      "*/bin/plannotator-agent annotate *" = "allow";
      "git *" = "ask";
      "git status" = "allow";
      "git diff" = "allow";
      "git diff --stat" = "allow";
      "git log" = "allow";
      "git log --oneline" = "allow";
      "ls" = "allow";
      "npm *" = "ask";
      "npm test" = "allow";
      "npm run lint" = "allow";
      "npm run lint-fix" = "allow";
      "npm run build" = "allow";
      "npm run typecheck" = "allow";
      "npm run test" = "allow";
      "npm run format" = "allow";
      "ruff check" = "allow";
      "ruff check --fix" = "allow";
      "ruff format" = "allow";
      "mypy ." = "allow";
      "jobspy search *" = "allow";
      "*|*" = "ask";
      "*&&*" = "ask";
      "*||*" = "ask";
      "*;*" = "ask";
      "*&*" = "ask";
      "su" = "deny";
      "sudo *" = "deny";
      "nixos-rebuild *" = "deny";
      "home-manager *" = "deny";
    };
    skills = {
      jobspy = "allow";
      caveman = "allow";
      ask-user = "allow";
      "plannotator-annotate" = "allow";
      "plannotator-last" = "allow";
      "plannotator-review" = "allow";
      "tuicr-review" = "allow";
      "resume-qna" = "allow";
      "job-apply" = "allow";
    };
    special = {
      external_directory = "ask";
      "external_directory:${constants.my-home-dir}/.agents/skills/*" = "allow";
      "external_directory:${constants.my-home-dir}/Downloads/SDR/current-resume/*" = "allow";
      "external_directory:${constants.my-home-dir}/.config/job-apply/*" = "allow";
      "external_directory:${constants.my-home-dir}/.local/state/job-apply/*" = "allow";
    };
  };

  home.file.".pi/agent/extensions/pi-permission-system/config.json".text = builtins.toJSON {
    debug = true;
    yoloMode = false;
  };
  home.file.".pi/agent/extensions/pi-yolo-toggle/index.ts".text = ''
    type PermissionSystemApi = {
      toggleYoloMode(options?: { persist?: boolean; source?: string }): {
        yoloMode: boolean;
        error?: string;
      };
    };

    type PermissionSystemGlobal = typeof globalThis & {
      __piPermissionSystem?: PermissionSystemApi;
    };

    export default function (pi: any) {
      pi.registerShortcut("ctrl+alt+y", {
        description: "Toggle YOLO mode for this session",
        handler: (ctx: any) => {
          const api = (globalThis as PermissionSystemGlobal).__piPermissionSystem;

          if (!api) {
            ctx.ui.notify("pi-permission-system is not available", "error");
            return;
          }

          const result = api.toggleYoloMode({
            persist: false,
            source: "yolo-toggle-shortcut",
          });

          if (result.error) {
            ctx.ui.notify(result.error, "error");
            return;
          }

          ctx.ui.notify(
            `YOLO mode ''${result.yoloMode ? "enabled" : "disabled"} for this session`,
            "info",
          );
        },
      });
    }
  '';
  home.file.".pi/agent/extensions/pi-emote/emotes/cyber-greymane".source =
    "${testPiEmotesRepo}/emotes/cyber-greymane";
  home.file.".pi/agent/extensions/pi-emote/config.json".text = builtins.toJSON {
    terminals = [
      {
        match = "tmux";
        render = "auto";
      }
    ];
    emotes = [
      {
        model = "*";
        emote-set = "cyber-greymane";
      }
    ];
  };
  home.file.".pi/web-search.json".text = builtins.toJSON {
    provider = "exa";
    workflow = "none";
    searchModel = "openai/gpt-6-luna";
    summaryModel = "openai/gpt-6-luna";
  };

  systemd.user.services.pi-install-packages = {
    Unit.Description = "Install pi packages";
    Service = {
      Type = "oneshot";
      TimeoutStartSec = "60s";
      ExecStart = "${piInstallPackages}/bin/pi-install-packages";
    };
    Install.WantedBy = [ "default.target" ];
  };
}

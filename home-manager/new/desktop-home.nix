{ pkgs, config, lib, ...}: 
let
  constants = import ./common-constants.nix; 
  plannotatorTailscale = import ../../nix/plannotator/tailscale-settings.nix;
  /* openclawNoTools = (pkgs.openclawPackages.withTools {
    excludeToolNames = [ "ffmpeg" "git" "ripgrep" ];
  }).openclaw; */
in with constants;
{
  imports = [ ./common-home.nix ];

  home.packages = with pkgs; [
    sensible-utils # :NOTE: added
    xdg-utils # :NOTE: added
    libnotify # :NOTE: added
    wifitui # :NOTE: added
    zoom-us # :NOTE: added
    remmina # :NOTE: added
    xmessage # :NOTE: added
    tailscale # :NOTE: added

    kdePackages.dolphin
    nautilus
    obs-studio

    ollama-cuda
    llama-cpp-cuda

    # :NOTE: ComfyUI with CUDA (prebuilt torch wheels); data/models live in
    # ~/.config/comfy-ui. Run with `comfy-ui --open` (add `--enable-manager`
    # for ComfyUI-Manager). RTX 4070 is supported by the bundled wheels.
    comfy-ui-cuda
    # openclawNoTools
    # openclaw-gateway
    
    nvtop
  ];

  programs.plannotator-agent.tailscale.enable = true;
  programs.zsh.shellAliases.plannotator-serve =
    "sudo tailscale serve --https=${toString plannotatorTailscale.httpsPort} --bg ${toString plannotatorTailscale.localPort}";
  
  /*
  # :NOTE: open claw setup
  programs.openclaw = {
    enable = true;
    excludeTools = [ "ffmpeg" "git" "ripgrep" ]; # tools you already have
    package = pkgs.openclaw-gateway; # :NOTE: use openclaw-gateway until they fix this issue: https://github.com/openclaw/nix-openclaw/pull/81
    # config = {
    #   gateway = {
    #     mode = "local";
    #     # auth = {
    #     #   # token = "<gatewayToken>"; # or set OPENCLAW_GATEWAY_TOKEN env
    #     # };
    #   };
    #   channels.telegram = {
    #     tokenFile = "/run/secrets/OPENCLAW_TELEGRAM_BOT_TOKEN";
    #     allowFrom = [ 7696196772 ];
    #   };
    # };
    
    instances.default = {
      enable = true;
      systemd.enable = true;
      config = {
        gateway = {
          mode = "local";
          auth = {
            token = "nJgh6CqBrdYX0Nxpv6nuxTYJxpO1XxlGdF/Uo2mJFMM="; # or set OPENCLAW_GATEWAY_TOKEN env
          };
        };
        channels.telegram = {
          enabled = true;
          tokenFile = "/run/secrets/OPENCLAW_TELEGRAM_BOT_TOKEN";
          dmPolicy = "allowlist";
          allowFrom = [ 7696196772 ];
        };
        models = {
          mode = "merge";
          providers = {
            ollama = {
              baseUrl = "http://localhost:11434/";
              api = "ollama";
              models = [
                {
                  id = "qwen3.5:latest";
                  name = "qwen3.5:latest";
                  contextWindow = 64000;
                }
                {
                  id = "gemma4:12b-it-qat";
                  name = "gemma4:12b-it-qat";
                  contextWindow = 64000;
                }
              ];
            };
          };
        };
        agents.defaults = {
          model = "openai/gpt-6-luna";
        };
      };
      plugins = [
        { source = "github:openclaw/nix-steipete-tools/5f677a283da837cad26c1ce982d85ee181085fc6?dir=tools/summarize"; }
        { source = "github:openclaw/nix-steipete-tools/5f677a283da837cad26c1ce982d85ee181085fc6?dir=tools/gogcli"; }
        { source = "github:openclaw/nix-steipete-tools/5f677a283da837cad26c1ce982d85ee181085fc6?dir=tools/goplaces"; }
        # { source = "github:openclaw/nix-steipete-tools/5f677a283da837cad26c1ce982d85ee181085fc6?dir=tools/bird"; }
        { source = "github:dmille56/jobspy-plugin/a858eb0324ace1f0de7ab65f5a4e7d8ecd6947e3"; }
      ];
    };

    # customPlugins = [
    #   {
    #     source = "github:openclaw/nix-steipete-tools/5f677a283da837cad26c1ce982d85ee181085fc6?dir=tools/summarize";
    #   }
    # ];
  };
  */
  
  # Disabled OpenClaw plugin workaround:
  # home.activation.clearOpenclawSkillFiles = lib.hm.dag.entryBefore ["checkLinkTargets"] ''
  #   for skill_dir in ~/.openclaw/workspace/skills/*/; do
  #     for skill_file in "$skill_dir"*; do
  #       if [ -f "$skill_file" ] && [ ! -L "$skill_file" ]; then
  #         $DRY_RUN_CMD rm -f "$skill_file"
  #       fi
  #     done
  #   done
  # '';

  # Disabled OpenClaw plugin workaround:
  # home.activation.fixOpenclawSkillSymlinks = lib.hm.dag.entryAfter ["writeBoundary"] ''
  #   for skill_dir in ~/.openclaw/workspace/skills/*/; do
  #     for skill_file in "$skill_dir"*; do
  #       if [ -L "$skill_file" ]; then
  #         target=$(readlink "$skill_file")
  #         $DRY_RUN_CMD cp --remove-destination "$target" "$skill_file"
  #       fi
  #     done
  #   done
  # '';
  
  /* systemd.user.services."openclaw-gateway" = {
    Service = {
      EnvironmentFile = "/run/secrets/rendered/openclaw-gateway-env";
    };
  };
  */
  
  /* home.file.".openclaw/openclaw.json".force = true;  # :NOTE: clobber existing openclaw config */
  
  home.file.".background-image".source = my-desktop-background-image;
  
  home.file.".xmobarrc".source = "${my-dotfile-dir}/xmobarrc";
  
  home.sessionVariables = {
    # OPENCLAW_GATEWAY_TOKEN = "$(cat /run/secrets/OPENCLAW_GATEWAY_TOKEN)";
    # OPENCLAW_TELEGRAM_BOT_TOKEN = "$(cat /run/secrets/OPENCLAW_TELEGRAM_BOT_TOKEN)";
    # TELEGRAM_BOT_TOKEN = "$(cat /run/secrets/OPENCLAW_TELEGRAM_BOT_TOKEN)";
    # OPENCLAW_CONTAINER = "openclaw";
    # OPENCLAW_NIX_MODE = "1";
    MY_MACHINE_ID = "desktop";
    PLANNOTATOR_ALLOWED_HOSTS = plannotatorTailscale.hostname;
    PLANNOTATOR_REMOTE = "1";
    PLANNOTATOR_PORT = toString plannotatorTailscale.localPort;
  };

}

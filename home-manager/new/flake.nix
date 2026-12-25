# :NOTE: to how pin a package.
# 1. go find the revision from nixos hydra (where the package is still passing): https://hyrdra.nixos.org
# 2. add to inputs: YOURPACKAGE-revision.url = "github:NixOS/nixpkgs/GIT-REVISION-HASH"
# 3. add to outputs: YOURPACKAGE-revision
# 4. let YOURPACKAGE-overlay = final: prev: {
#      aider-chat-full = aider-chat-full-revision.legacyPackages.${prev.stdenv.hostPlatform.system}.aider-chat-full;
#    };
# 5. (add the overlays to your modules) 
# ie. modules = [
#     { nixpkgs.overlays = [ YOURPACKAGE-overlay ]; }
# ... rest of your config...
#
# see here for more: https://www.aalbacetef.io/blog/nix-pinning-a-specific-package-version-in-a-flake-using-overlays/
{
  description = "NixOS Flake";

  nixConfig = {
    extra-substituters = [ "https://cache.numtide.com" ];
    extra-trusted-public-keys = [
      "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
    ];
  };

  inputs = {
    nixpkgs = {
      url = "github:nixos/nixpkgs/nixpkgs-unstable";
    };

    tmux-animated = {
      url = "github:jonaburg/tmux-animated/animations";
      flake = false;
    };

    dracula-plymouth = {
      url = "github:dracula/plymouth";
      flake = false;
    };

    aider-chat-full-revision.url = "github:NixOS/nixpkgs/2b69405f19c7004b832a7410c8aefa9d859feea3";
    
    # :NOTE: we're pinning ollama because I'm getting tired of updating everytime i update nixpkgs lol
    ollama-revision.url = "github:NixOS/nixpkgs/efe6f071ede9d21c37462d2d6682d5e670099684";
    # Keep the CUDA build stable across routine nixpkgs updates.
    llama-cpp-revision.url = "github:nixos/nixpkgs/c6886d43ba48ee635b6fdd0959ce725b4d72efd2";

    # :NOTE: keep the Kokoro/ONNX Runtime Python closure from rebuilding on normal nixpkgs updates.
    kokoro-onnx-revision.url = "github:NixOS/nixpkgs/01fbdeef22b76df85ea168fbfe1bfd9e63681b30";

    # :NOTE: ComfyUI with prebuilt CUDA PyTorch wheels (desktop has an RTX 4070).
    # Pinned to a release tag; bump deliberately via `nix flake lock --update-input comfyui-nix`.
    comfyui-nix.url = "github:utensils/comfyui-nix/v0.50.0";

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    yazi-flavors = {
      url = "github:yazi-rs/flavors";
      flake = false;
    };

    tmux-fzf-links = {
      url = "github:alberti42/tmux-fzf-links";
      flake = false;
    };

    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nix-openclaw = {
      url = "github:openclaw/nix-openclaw/64d410666821866c565e048a4d07d6cf5d8e494e";
    };
    
    nix-steipete-tools.url = "github:openclaw/nix-steipete-tools";
    
    llm-agents.url = "github:numtide/llm-agents.nix";

    drawiterm = {
      url = "github:dmille56/drawiterm";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    
    opentmux = {
      url = "github:dmille56/opentmux";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    
    jobspy-plugin.url = "github:dmille56/jobspy-plugin";

    resume-qna = {
      url = "github:dmille56/resume-qna";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    job-apply-skill = {
      url = "github:dmille56/job-apply-skill";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    blue-prince-parlor-solver = {
      url = "github:dmille56/blueprince-parlor-solver";
      inputs.nixpkgs.follows = "nixpkgs";
    };

  };

  outputs = inputs@{ nixpkgs, home-manager, sops-nix, nix-openclaw, aider-chat-full-revision, ollama-revision, llama-cpp-revision, kokoro-onnx-revision, comfyui-nix, drawiterm, llm-agents, opentmux, jobspy-plugin, blue-prince-parlor-solver, ... }:
    let
      const = import (builtins.toPath "/home/dono/dotfiles/home-manager/new/common-constants.nix");
      hostSystem = "x86_64-linux";
      llm-agents-cache-overlay = final: _prev: {
        # Use llm-agents.nix's pinned package set so Numtide's cache hashes match.
        llm-agents = llm-agents.packages.${final.stdenv.hostPlatform.system};
      };
      ollamaPkgs = import ollama-revision {
        system = hostSystem;
        config.allowUnfree = true;
      };
      llamaCppPkgs = import llama-cpp-revision {
        system = hostSystem;
        config.allowUnfree = true;
      };
      kokoroOnnxPkgs = import kokoro-onnx-revision {
        system = hostSystem;
        config.allowUnfree = true;
      };
      my-machine-id =
        let
          value = builtins.getEnv "MY_MACHINE_ID";
        in
          if value == "desktop" || value == "laptop"
          then value
          else builtins.throw ''
            MY_MACHINE_ID must be set to desktop or laptop.
            Example: MY_MACHINE_ID=desktop nixos-rebuild switch --impure
          '';
      my-host-name =
        if my-machine-id == "laptop" then "${const.my-laptop-hostname}"
        else if my-machine-id == "desktop" then "${const.my-desktop-hostname}"
        else builtins.throw "Unknown host-name: ${my-machine-id}";

      aider-overlay = final: prev: {
        aider-chat-full = aider-chat-full-revision.legacyPackages.${prev.stdenv.hostPlatform.system}.aider-chat-full;
      };

      gogcli-overlay = final: prev: {
        gogcli = inputs.nix-steipete-tools.packages.${prev.stdenv.hostPlatform.system}.gogcli;
      };
      
      local-ai-overlay = final: prev: {
        ollama-cuda = ollamaPkgs.ollama-cuda;
        llama-cpp-cuda = llamaCppPkgs.llama-cpp.override { cudaSupport = true; };
      };

      tmux-animated-overlay = final: prev: {
        tmux = prev.tmux.overrideAttrs (old: {
          pname = "tmux-animated";
          version = "3.8";
          src = inputs.tmux-animated;
          patches = [ ];
          nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ final.autoreconfHook ];
        });
      };
      
      openclaw-gateway-fixed-overlay = final: prev: {
        openclaw-gateway = final.runCommand "openclaw-gateway-fixed" {
          inherit (prev.openclaw-gateway) meta;
          nativeBuildInputs = [final.gnused];
        } ''
          cp -r ${prev.openclaw-gateway} $out
          chmod -R u+w $out
          for ext_dir in $out/lib/openclaw/extensions/*/; do
            ext_name=$(basename "$ext_dir")
            manifest="$ext_dir/openclaw.plugin.json"
            dist_dir="$out/lib/openclaw/dist/extensions/$ext_name"
            if [ -f "$manifest" ] && [ -d "$dist_dir" ]; then
              cp "$manifest" "$dist_dir/"
            fi
          done
          for wrapper in $out/bin/*; do
            if [ -f "$wrapper" ]; then
              sed -i "s|${prev.openclaw-gateway}|$out|g" "$wrapper"
            fi
          done
        '';
      };
      
    in
    {
      nixosConfigurations.${my-host-name} = nixpkgs.lib.nixosSystem {
        modules = [
          ({ pkgs, ... }:
            let
              draculaPlymouth = pkgs.stdenvNoCC.mkDerivation {
                pname = "dracula-plymouth-theme";
                version = "1.0";
                src = inputs.dracula-plymouth;
                dontBuild = true;

                installPhase = ''
                  mkdir -p $out/share/plymouth/themes
                  cp -r $src/dracula $out/share/plymouth/themes/dracula
                  substituteInPlace $out/share/plymouth/themes/dracula/dracula.plymouth \
                    --replace-fail /usr/share/plymouth/themes/dracula $out/share/plymouth/themes/dracula
                '';
              };
            in
            {
              boot.plymouth = {
                enable = true;
                theme = "dracula";
                themePackages = [ draculaPlymouth ];
              };

              boot.consoleLogLevel = 3;
              boot.kernelParams = [
                "quiet"
                "splash"
                "rd.udev.log_level=3"
                "rd.systemd.show_status=auto"
              ];
            })

          { 
            nixpkgs.overlays = [ 
              aider-overlay
              nix-openclaw.overlays.default
              openclaw-gateway-fixed-overlay
              drawiterm.overlays.default
              gogcli-overlay
              local-ai-overlay
              tmux-animated-overlay
              opentmux.overlays.default
              llm-agents-cache-overlay
              jobspy-plugin.overlays.default
              comfyui-nix.overlays.default # provides pkgs.comfy-ui / pkgs.comfy-ui-cuda
            ]; 
          }

          (builtins.toPath "${const.my-dotfile-nix-dir}/${my-machine-id}-configuration.nix")

          # :NOTE: sops-nix is now added at the system level so secrets are
          # decrypted at boot, before any user session starts
          sops-nix.nixosModules.sops
          
          nix-openclaw.nixosModules.openclaw-gateway

          # make home-manager as a module of nixos
          # so that home-manager configuration will be deployed automatically when executing `nixos-rebuild switch`
          home-manager.nixosModules.home-manager
          {
            home-manager.useGlobalPkgs = true;
            home-manager.useUserPackages = true;
            home-manager.backupFileExtension = "backup";
            home-manager.extraSpecialArgs = {
              yaziFlavors = inputs.yazi-flavors;
              tmuxFzfLinks = inputs.tmux-fzf-links;
            };

            home-manager.users.dono = import (builtins.toPath "${const.my-dotfile-nix-dir}/${my-machine-id}-home.nix");

            home-manager.sharedModules = [
              sops-nix.homeManagerModules.sops
              nix-openclaw.homeManagerModules.openclaw
              inputs.resume-qna.homeManagerModules.resume-qna
              inputs.job-apply-skill.homeManagerModules.job-apply
              blue-prince-parlor-solver.homeManagerModules.default
            ];

            home-manager.extraSpecialArgs = {
              inherit kokoroOnnxPkgs;
            };
          }
        ];
      };
    };
}

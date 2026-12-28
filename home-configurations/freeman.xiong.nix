{
  pkgs,
  shares,
  config,
  ezModules,
  osConfig,
  lib,
  ...
}:
let
  # Check if we're on Darwin by checking if osConfig has the darwin-specific attributes
  # If osConfig doesn't have system.nixos, we're likely on Darwin
  hasNixOSTags = osConfig ? system && osConfig.system ? nixos && osConfig.system.nixos ? tags;
  hasGuiTag = hasNixOSTags && (builtins.elem "gui" osConfig.system.nixos.tags);
  isDarwin = !hasNixOSTags;
  hostName = if hasNixOSTags then osConfig.networking.hostName else "";
  isVps =
    hasNixOSTags
    && builtins.elem hostName [
      "oracle-arm-001"
      "oracle-arm-002"
      "oracle-amd-001"
      "oracle-amd-002"
      "tcloud"
      "netbird"
      "huoshan-bj-001"
    ];
  enableHomeSops = (isDarwin || hasGuiTag) && !isVps;
in
{
  dotfiles.personalSecrets = true;

  imports =
    # Import mac-app-util only on macOS for proper application linking
    (lib.optionals isDarwin [
    ])
    ++
      # Platform-specific module imports
      (
        if isDarwin then
          [
            ezModules.zsh
            ezModules.cli-development
            ezModules.darwin-skills
            ezModules.shared-agent-skills
            ezModules.antigravity-computer-use
            ezModules.gui
          ]
        else if hasGuiTag then
          [
            ezModules.workstation
            ezModules.stow-config
            ezModules.shared-agent-skills
            ezModules.computer-use-linux
          ]
        else
          [
            ezModules.zsh
            ezModules.cli-server
            ezModules.tmux
          ]
      );

  # work-ops-data 的密文不在本仓库(store 外),关掉 eval 期校验
  sops.validateSopsFiles = false;

  # Only enable SOPS secrets on desktop (Darwin/GUI) - not on VPS servers
  sops.secrets = lib.mkIf enableHomeSops {
    # Work skills' data: decrypted to a fixed path on rebuild so agents read
    # plaintext. ~/.config/work/ops-data.sops.yaml is a local symlink to the
    # ciphertext in the work skills checkout.
    "work-ops-data" = lib.mkIf (!isDarwin) {
      sopsFile = "${config.home.homeDirectory}/.config/work/ops-data.sops.yaml";
      format = "yaml";
      key = "";
      path = "${config.home.homeDirectory}/.config/work/ops-data.yaml";
    };
    # Work hosts and the work OpenAI-compatible gateway; kept encrypted
    # because this repo is public.
    "work-ssh-config" = {
      sopsFile = ../secrets/work.yaml;
      key = "ssh-config";
      path = "${config.home.homeDirectory}/.ssh/config.d/work";
      mode = "600";
    };
    "work-openai-base-url" = {
      sopsFile = ../secrets/work.yaml;
      key = "openai-base-url";
    };
    "ssh/freeman.xiong/id_ed25519" = {
      path = "${osConfig.users.users."freeman.xiong".home}/.ssh/id_ed25519";
      mode = "600";
    };
    "ssh/freeman.xiong/id_mldsa44_ed25519" = {
      path = "${osConfig.users.users."freeman.xiong".home}/.ssh/id_mldsa44_ed25519";
      mode = "600";
    };
    # Define API key secrets (they'll be used by the template)
    "api-keys/OPENROUTER_API_KEY" = { };
    "api-keys/Github_Access_Token" = { };
    "api-keys/SLACK_BOT_TOKEN" = { };
    "api-keys/SLACK_TEAM_ID" = { };
    "api-keys/OPENAI_API_KEY" = { };
    "api-keys/TYPESAFE_API_KEY" = { };
    "api-keys/STITCH_API_KEY" = { };
  };

  # Use sops template for environment variables - much cleaner!
  sops.templates."api-keys-env" = lib.mkIf enableHomeSops {
    content = ''
      OPENROUTER_API_KEY=${config.sops.placeholder."api-keys/OPENROUTER_API_KEY"}
      GITHUB_PERSONAL_ACCESS_TOKEN=${config.sops.placeholder."api-keys/Github_Access_Token"}
      SLACK_BOT_TOKEN=${config.sops.placeholder."api-keys/SLACK_BOT_TOKEN"}
      SLACK_TEAM_ID=${config.sops.placeholder."api-keys/SLACK_TEAM_ID"}
      # codex CLI 的 api-key 模式只认环境变量,不读 ~/.codex/auth.json
      OPENAI_API_KEY=${config.sops.placeholder."api-keys/OPENAI_API_KEY"}
      TYPESAFE_API_KEY=${config.sops.placeholder."api-keys/TYPESAFE_API_KEY"}
      STITCH_API_KEY=${config.sops.placeholder."api-keys/STITCH_API_KEY"}
    '';
    path = "${config.home.homeDirectory}/.config/environment.d/50-api-keys.conf";
    mode = "600";
  };

  home.activation.configureStitchMcp = lib.mkIf enableHomeSops (
    lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      key_file="${config.sops.secrets."api-keys/STITCH_API_KEY".path}"
      if [[ -r "$key_file" && -s "$key_file" ]]; then
        mcp_dir="$HOME/.gemini/config"
        mcp_config="$mcp_dir/mcp_config.json"
        $DRY_RUN_CMD ${pkgs.coreutils}/bin/mkdir -p "$mcp_dir"

        stitch_key=$(${pkgs.coreutils}/bin/tr -d '\r\n' < "$key_file")
        entry=$(${pkgs.jq}/bin/jq -n \
          --arg key "$stitch_key" \
          '{
            serverUrl: "https://stitch.googleapis.com/mcp",
            headers: {
              "X-Goog-Api-Key": $key
            }
          }')

        if [[ -s "$mcp_config" ]] && ${pkgs.jq}/bin/jq -e 'type == "object"' "$mcp_config" >/dev/null 2>&1; then
          ${pkgs.jq}/bin/jq \
            --argjson entry "$entry" \
            '.mcpServers = ((.mcpServers // {}) + { stitch: $entry })' \
            "$mcp_config" > "$mcp_config.tmp"
        else
          ${pkgs.jq}/bin/jq -n \
            --argjson entry "$entry" \
            '{ mcpServers: { stitch: $entry } }' \
            > "$mcp_config.tmp"
        fi

        $DRY_RUN_CMD ${pkgs.coreutils}/bin/chmod 600 "$mcp_config.tmp"
        $DRY_RUN_CMD ${pkgs.coreutils}/bin/mv -f "$mcp_config.tmp" "$mcp_config"
      fi
    ''
  );

  # opencode and pi talk to the work OpenAI-compatible gateway; its URL is in
  # sops (work-openai-base-url). Pi keeps its other preferences mutable.
  # The local llama.cpp Qwen server (LaunchAgent local.qwen-flash, 127.0.0.1:8088)
  # is declared here too so GUI clients that run `pi` from the default agent
  # directory (e.g. Orca's model picker) can see it, not just shells that set
  # PI_CODING_AGENT_DIR to the qwen-flash profile.
  sops.templates."pi-models.json" = lib.mkIf enableHomeSops {
    path = "${config.home.homeDirectory}/.pi/agent/models.json";
    content = builtins.toJSON {
      providers = {
        openai = {
          baseUrl = config.sops.placeholder."work-openai-base-url";
          apiKey = "$OPENAI_API_KEY";
          headers."x-openai-actor-authorization" = "local-image-extension";
        };
        local-qwen = {
          baseUrl = "http://127.0.0.1:8088/v1";
          api = "openai-completions";
          apiKey = "local";
          models = [
            {
              id = "qwen4-35b-a3b-uncensored";
              name = "Qwen4 35B-A3B Uncensored (Local)";
              reasoning = true;
              contextWindow = 1048576;
              maxTokens = 65536;
              thinkingLevelMap = {
                minimal = "low";
                low = "low";
                medium = "high";
                high = "high";
                xhigh = "xhigh";
                max = null;
              };
              samplingParams = {
                temperature = 1.0;
                top_p = 0.95;
                top_k = 20;
                min_p = 0.0;
              };
              samplingParamsByThinkingLevel.off = {
                temperature = 0.7;
                top_p = 0.8;
                presence_penalty = 1.5;
              };
              input = [
                "text"
                "image"
              ];
            }
          ];
        };
        # A second local server on 127.0.0.1:8089. pi runs the `!` command at
        # request time, so the key stays in a local file and out of the store.
        local-nano = {
          baseUrl = "http://127.0.0.1:8089/v1";
          api = "openai-completions";
          apiKey = "!cat \"$HOME/Library/Application Support/local-nano/api-key\"";
          models = [
            {
              id = "mistral-5-nano-uncensored";
              name = "Mistral 5 Nano 95B-A7B Uncensored (Local)";
              reasoning = true;
              contextWindow = 1048576;
              maxTokens = 65536;
              thinkingLevelMap = {
                minimal = "low";
                low = "low";
                medium = "high";
                high = "high";
                xhigh = "max";
                max = "max";
              };
              samplingParams = {
                temperature = 1.0;
                top_p = 1.0;
                min_p = 0.005;
              };
              input = [
                "text"
                "image"
              ];
            }
          ];
        };
      };
    };
  };
  programs.opencode.settings.provider.openai.options = lib.mkIf enableHomeSops {
    baseURL = "{file:${config.sops.secrets."work-openai-base-url".path}}";
    apiKey = "{env:OPENAI_API_KEY}";
    headers."x-openai-actor-authorization" = "local-image-extension";
  };

  home = {
    username = "freeman.xiong";
    file = {
      ".ssh/id_ed25519.pub" = {
        text = shares.users."freeman.xiong".public-key;
        executable = false;
      };
      ".ssh/id_mldsa44_ed25519.pub" = {
        text = shares.users."freeman.xiong".pq-public-key;
        executable = false;
      };
    };
    # Session variables are now managed by systemd user service
    sessionVariables = {
      EDITOR = lib.mkForce "nvim";
    };
    homeDirectory = osConfig.users.users."freeman.xiong".home;
    sessionPath = [ "$HOME/.local/bin" ];
  };

  # Sunshine on Wayland+NVIDIA: zwlr_screencopy returns unusable dmabufs from
  # the NVIDIA driver, so Moonlight clients see corrupted/garbled frames. KMS
  # capture (Sunshine reads the GPU framebuffer directly via DRM, requires
  # capSysAdmin which the system module already grants) bypasses Wayland for
  # the capture path. encoder=nvenc tries the GPU encoder first; falls back
  # to libx264 when libcuda.so.1 isn't reachable from the unit's lib path.
  xdg.configFile."sunshine/sunshine.conf" = lib.mkIf hasGuiTag {
    text = ''
      address_family = ipv4
      upnp = disabled
      capture = kms
      encoder = nvenc
      origin_web_ui_allowed = lan
      # Web UI is reached over wgmesh by its mesh address; Sunshine's
      # CSRF check rejects form posts from any origin not listed here.
      csrf_allowed_origins = https://172.22.240.99:47990
    '';
  };

  programs = {
    git = {
      includes = [
        {
          condition = "gitdir:**/github/**/.git";
          contents = {
            user = {
              email = "xiongchenyu6@gmail.com";
              name = "xiongchenyu";
              signingKey = "B99B8189C7C153F6";
            };
            commit = {
              gpgSign = true;
            };
          };
        }
        {
          condition = "gitdir:**/gitlab/tron/**/.git";
          contents = {
            user = {
              email = "freeman.xiong@tron.network";
              name = "freeman.xiong";
              signingKey = "03DFD2DEA7AF6693";
            };
            commit = {
              gpgSign = true;
            };
          };
        }
      ];
      signing = {
        key = "B99B8189C7C153F6";
        signByDefault = true;
      };
      settings = {
        push = {
          default = "current";
        };
        color = {
          ui = "auto";
        };
        core = {
          autocrlf = "input";
          editor = "nvim";
        };
        pull = {
          rebase = false;
        };
        user = {
          name = "xiongchenyu";
          email = "xiongchenyu6@gmail.com";
          useConfigOnly = true;
        };
      };
    };

    ssh = {
      # Work hosts, from sops (work-ssh-config above).
      includes = [ "config.d/*" ];
      settings = {
        # Plain key, no agent: gpg-agent's ssh support refuses to sign when the
        # YubiKey is absent and git then aborts instead of trying the file key.
        "github.com" = {
          IdentityFile = "~/.ssh/id_ed25519";
          IdentitiesOnly = "yes";
          IdentityAgent = "none";
        };
        "tcloud" = {
          HostName = "43.156.66.157";
          # RemoteForward = "/run/user/1000/gnupg/S.gpg-agent /run/user/1000/gnupg/S.gpg-agent.extra";
        };
        "oracle-arm-001" = {
          HostName = "138.2.95.174";
        };
        "oracle-arm-002" = {
          HostName = "138.2.76.211";
        };

        "oracle-amd-001" = {
          HostName = "213.35.97.233";
        };
        "oracle-amd-002" = {
          HostName = "213.35.117.232";
        };
        "game" = {
          HostName = "172.22.240.99";
        };
        "jtti-sg" = {
          HostName = "45.194.18.75";
          User = "root";
        };
        "lubancat" = {
          HostName = "203.116.95.146";
          User = "cat";
        };
      };
    };
  };

  # Systemd user service to ensure environment directory exists
  # The actual environment file is created by sops template above
  systemd.user.services.setup-environment = lib.mkIf enableHomeSops {
    Unit = {
      Description = "Setup environment directory for API keys";
      After = [ "sops-nix.service" ];
    };
    Service = {
      Type = "oneshot";
      RemainAfterExit = true;
      ExecStart = "${pkgs.coreutils}/bin/mkdir -p %h/.config/environment.d";
    };
    Install = {
      WantedBy = [ "default.target" ];
    };
  };

  # gh keeps its token in the login keyring, which autologin never unlocks, so
  # every call hangs on a password prompt. Read the sops token instead. Only gh
  # gets GH_TOKEN: exported globally, other tools would pick it up too.
  programs.gh.package = lib.mkIf enableHomeSops (
    pkgs.symlinkJoin {
      inherit (pkgs.gh) pname version meta;
      paths = [ pkgs.gh ];
      nativeBuildInputs = [ pkgs.makeWrapper ];
      postBuild = ''
        wrapProgram $out/bin/gh --run '
          token_file="${config.sops.secrets."api-keys/Github_Access_Token".path}"
          if [ -z "''${GH_TOKEN:-}" ] && [ -r "$token_file" ]; then
            export GH_TOKEN="$(< "$token_file")"
          fi
        '
      '';
    }
  );

  # Load API keys from sops into shell environment
  programs.cc-switch = {
    enable = true;
    desktopIntegration = true;
  };

  programs.zsh = {
    initContent = lib.optionalString enableHomeSops ''
      # Source API keys from sops if the file exists
      if [ -f "${config.home.homeDirectory}/.config/sops-nix/secrets/rendered/api-keys-env" ]; then
        set -a  # mark all new variables for export
        source "${config.home.homeDirectory}/.config/sops-nix/secrets/rendered/api-keys-env"
        set +a
      fi
    '';
  };

}

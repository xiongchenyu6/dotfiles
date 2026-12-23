# Edit
{
  inputs,
  lib,
  ezModules,
  config,
  pkgs,
  ...
}:
{
  imports = with inputs; [
    ./hardware-configuration.nix
    ezModules.root
    ezModules."freeman.xiong"
    ezModules.misc
    ezModules.client-cli
    ezModules.gui
    ezModules.vr
    ezModules.core
    ezModules.wgmesh
    ezModules.greetd
    ezModules.virtualisation
    #ezModules.falcon-sensor
    ezModules.wayland
    ezModules.openfortivpn-config
    ezModules.sing-box-client
    ezModules.nas
    lanzaboote.nixosModules.lanzaboote
    nixos-hardware.nixosModules.lenovo-legion-16ach6h-hybrid
    srvos.nixosModules.desktop
    srvos.nixosModules.mixins-tracing
    # Import Hashtopolis agent module from NUR packages
    xiongchenyu6.nixosModules.hashtopolis-agent
    xiongchenyu6.nixosModules.codexpro
    xiongchenyu6.nixosModules.happier
    {
      topology.self.interfaces.home = {
        type = "wireguard";
        addresses = [ "172.22.240.99/27" ];
      };
    }
    ./dnf-native.nix
    ./hashtopolis-agent.nix
    ./codexpro.nix
    ./happier.nix
    ./waydroid.nix
    ./rustdesk.nix
    # ./vast-cli.nix  # Moved to home-manager module
  ];

  my.sing-box-client = {
    enable = true;
    toggleUsers = [ "freeman.xiong" ];
  };

  system.nixos.tags = [
    "nvidia"
    "gui"
  ];

  nixpkgs.overlays = [
    # WeChat's upstream deb is still at 4.1.13.29, but the Wayback Machine
    # capture nixpkgs falls back to now redirects to an older upload. Fetch
    # the same 4.1.13.29 artifact straight from upstream instead.
    (_: prev: {
      wechat = prev.wechat.overrideAttrs (_: {
        src = prev.fetchurl {
          url = "https://dldir1v6.qq.com/weixin/Universal/Linux/WeChatLinux_x86_64.deb";
          hash = "sha256-1bIcbiEYaliywv1BcSpO+Q+UUnNZMaa4UA6FxbCROws=";
        };
      });
    })
    # aw-core imports playhouse.sqlite_ext, which peewee 4 no longer ships;
    # nixpkgs moved peewee to 4.x but keeps peewee_3, so build aw-core on it.
    (_: prev: {
      pythonPackagesExtensions = prev.pythonPackagesExtensions ++ [
        (pyfinal: pyprev: {
          aw-core = pyprev.aw-core.override { peewee = pyfinal.peewee_3; };
        })
      ];
    })
    # nixpkgs passes aw-qt's "--suffix PATH : …" as one string; the binary
    # wrapper Python apps now get rejects it. Pass the words separately.
    (_: prev: {
      aw-qt = prev.aw-qt.overridePythonAttrs (_: {
        makeWrapperArgs = [
          "--suffix"
          "PATH"
          ":"
          (prev.lib.makeBinPath [ prev.xdg-utils ])
        ];
      });
    })
    (_: prev: {
      nvidia-vaapi-driver = prev.nvidia-vaapi-driver.overrideAttrs (_: {
        version = "0.0.17-chrome-stream-format-switch";
        src = prev.fetchFromGitHub {
          owner = "imperishableSecret";
          repo = "nvidia-vaapi-driver";
          rev = "288a7ba79d47219ea6dea737ec8d684b53a8de36";
          hash = "sha256-wxgdf+Gln1Tv7S/EbVUNOpxJ4Z0Ew4VudBglX7d5XD8=";
        };
      });
    })
    # The hashtopolis agent pulls in the merged cudatoolkit. With patchelf
    # 0.19.2, addDriverRunpath aborts (shiftFile assertion) on binaries in
    # CUDA 13.4's cuda_gdb and cuda_sanitizer_api. Those are debugging tools
    # hashcat never loads, so leave them out of the merged toolkit.
    (_: prev: {
      cudaPackages = prev.cudaPackages.overrideScope (
        _: cprev: {
          # cudart stands in for the dropped packages (the toolkit's
          # arguments may not be null); symlinkJoin tolerates the duplicate.
          cudatoolkit = cprev.cudatoolkit.override {
            cuda_gdb = cprev.cuda_cudart;
            cuda_sanitizer_api = cprev.cuda_cudart;
          };
        }
      );
    })
  ];

  powerManagement.cpuFreqGovernor = "performance";

  hardware = {
    enableRedistributableFirmware = true;
    nvidia-container-toolkit.enable = true;
  };

  environment = {
    systemPackages = with pkgs; [
      cloudflare-warp
      android-tools # Replaces programs.adb
      inputs.lazynixos.packages.${pkgs.stdenv.hostPlatform.system}.default
      inputs.xiongchenyu6.packages.${pkgs.stdenv.hostPlatform.system}.larksuite-cli
      mangohud # in-game perf overlay (FPS/frametime/temps); ships 32-bit mangohud too
    ];
  };

  hardware.nvidia = {
    package = config.boot.kernelPackages.nvidiaPackages.latest;
    dynamicBoost.enable = true;
  };
  boot = {
    binfmt.emulatedSystems = [ "aarch64-linux" ];
    initrd.kernelModules = [
      "vfio_pci"
      "vfio"
      "vfio_iommu_type1"
    ];
    kernelModules = [
      "sp5100_tco" # AMD watchdog module for Legion 16ach6h
      "acpi_call" # exploratory: try to clear EC's persistent camera-disabled flag left by Lenovo Vantage
    ];
    kernelParams = [
      "iommu=pt"
      "xhci_hcd.quirks=270336"
      "usbcore.autosuspend=-1"
      #"usbcore.old_scheme_first=1"
      "sp5100_tco.nowayout=1" # Prefer automatic reboot over hard-freeze requiring manual power cycle
    ];

    extraModulePackages = with config.boot.kernelPackages; [ acpi_call ];

    # MT7921 (wlp4s0): PCIe ASPM lets the card doze between packets and the
    # wake-up shows as 10-20 ms latency spikes on an otherwise idle link.
    # Cost is a little battery; the WiFi is what lan-mouse rides on.
    extraModprobeConfig = "options mt7921e disable_aspm=1";

    kernel = {
      sysctl = {
        "net.ipv4.ip_forward" = 1;
        # Reboot instead of staying frozen: turn soft hangs / oops into a
        # panic, and make panics auto-reboot (systemd RuntimeWatchdog only
        # catches a full kernel lockup, not a GPU/compositor freeze).
        "kernel.panic" = 10; # auto-reboot 10s after a panic
        "kernel.panic_on_oops" = 1; # an oops becomes a panic
        "kernel.hung_task_panic" = 1; # task stuck in D-state too long -> panic
        "kernel.hung_task_timeout_secs" = 120;
        "kernel.softlockup_panic" = 1; # CPU soft lockup -> panic
      };
    };

    lanzaboote = {
      enable = true;
      pkiBundle = "/var/lib/sbctl";
    };

    loader = {
      systemd-boot.enable = lib.mkForce false;
      efi = {
        canTouchEfiVariables = true;
        efiSysMountPoint = "/boot";
      };
    };
  };

  systemd.services.ModemManager.enable = false;

  # patchelf 0.19 leaves bin/nvidia-powerd with overlapping LOAD segments and
  # the glibc 2.44 loader segfaults in dl_main. Hand the unpatched copy in
  # origBin to the loader directly instead.
  systemd.services.nvidia-powerd.serviceConfig.ExecStart =
    let
      nvidia = config.hardware.nvidia.package;
    in
    lib.mkForce "${pkgs.stdenv.cc.bintools.dynamicLinker} --library-path ${nvidia}/lib:${nvidia.libPath} ${nvidia.bin}/origBin/nvidia-powerd";

  # Hardware watchdog configuration: prefer automatic reboot over staying frozen.
  systemd.settings.Manager = {
    RuntimeWatchdogSec = "30s"; # Reboot if system hangs for 30 seconds
    RebootWatchdogSec = "10min"; # Allow 10 minutes for reboot to complete
    KExecWatchdogSec = "1min"; # Time for kexec reboot
  };

  # Local rebuilds compile CUDA (llama-cpp, whisper-cpp) and Rust packages in
  # parallel; the defaults (max-jobs = nproc, cores = all) on 27G RAM with only
  # zram swap thrash the desktop into a hard freeze. Cap the parallelism and
  # keep nix-daemon in a memory-limited, low-priority cgroup so a runaway build
  # gets throttled/OOM-killed instead of taking the session down.
  nix.settings = {
    max-jobs = 4;
    cores = 4;
  };
  systemd.services.nix-daemon.serviceConfig = {
    MemoryHigh = "16G";
    MemoryMax = "20G";
    CPUWeight = 20;
    IOWeight = 20;
  };

  # Enable watchdog daemon
  services.watchdogd = {
    enable = true;
    settings = {
      "device /dev/watchdog" = {
        timeout = 30; # Hardware watchdog timeout in seconds
        interval = 10; # Ping interval in seconds
        safe-exit = true; # Disable watchdog on clean exit when nowayout is not active
      };
      # Load average is not a hang signal: any 16-thread build exceeds 12 and
      # this used to reboot the box mid-rebuild. Real hangs are covered by the
      # hardware watchdog above.
      loadavg.enabled = false;
      meminfo = {
        enabled = true;
        interval = 60;
        warning = 0.85; # Warning at 85% memory usage
        critical = 0.95; # Critical at 95% memory usage (will trigger reboot)
      };
      filenr = {
        enabled = true;
        logmark = true;
      };
    };
  };

  networking =
    let
      file-path = builtins.split "/" (toString ./.);
      hostName = lib.last file-path;
    in
    {
      inherit hostName;
      # game is a local workstation, not part of any company DNS zone.
      # Unsetting the domain keeps gethostname() == $HOST (short name) so
      # the terminal's OSC 7 isLocal() check accepts cwd reports from the shell.
      domain = null;
      nameservers = [ "1.1.1.1" ];

      firewall = {
        enable = true;

        allowedTCPPorts = [
          89
          179
          5002
          6112
          6113
          6114
          6115
          6116
          6117
          6118
          6119
        ];
        allowedUDPPorts = [
          89
          179
          5353
          6112
          6113
          6114
          6115
          6116
          6117
          6118
          6119
          6696
          33434
        ];
        trustedInterfaces = [
          "virbr0"
          "virbr10"
        ]; # for libvirt
        # Sunshine (47984/47989/47990/48010 TCP, 47998-48002/48010 UDP) is
        # reachable only over wgmesh, not LAN/WiFi.
        interfaces.wgmesh.allowedTCPPorts = [
          22
          5173
          8080
          8443
          8765
          47984 # Sunshine HTTPS
          47989 # Sunshine HTTP (Moonlight pairing/serverinfo)
          47990 # Sunshine web UI
          48010 # Sunshine RTSP
        ];
        interfaces.wgmesh.allowedUDPPorts = [
          22
          47998 # Sunshine video
          47999 # Sunshine control
          48000 # Sunshine audio
          48002 # Sunshine mic
          48010
        ];
        interfaces.wt0.allowedTCPPorts = [ 22 ];
        interfaces.wt0.allowedUDPPorts = [ 22 ];
      };

      networkmanager = {
        enable = true;
        wifi = {
          powersave = true;
        };
        # This laptop sits in the office: eno1 gets the fixed office address
        # at boot instead of a DHCP lease (the office segment hands out leases
        # with no uplink). dad-timeout fails activation if the address is taken.
        ensureProfiles.profiles.office-eno1 = {
          connection = {
            id = "office-eno1";
            type = "ethernet";
            interface-name = "eno1";
            autoconnect = true;
            autoconnect-priority = 10;
          };
          ipv4 = {
            method = "manual";
            address1 = "10.171.150.103/24,10.171.150.1";
            dns = "8.8.8.8;8.8.4.4;";
            dad-timeout = 3000;
          };
          ipv6.method = "disabled";
        };
      };
      enableIPv6 = true;
      useDHCP = lib.mkDefault true;
    };

  services = {
    sunshine = {
      enable = true;
      # NVENC needs CUDA compiled in. The panel (eDP-1) hangs off the AMD
      # iGPU while NVENC lives on the RTX 3070, and NVIDIA's EGL cannot import
      # the iGPU's scanout buffers, so the patch makes KMS capture take the
      # GPU -> RAM -> GPU path whenever the monitor is not on the NVIDIA card.
      package = (pkgs.sunshine.override { cudaSupport = true; }).overrideAttrs (old: {
        patches = (old.patches or [ ]) ++ [ ../../packages/sunshine-hybrid-gpu-nvenc.patch ];
      });
      # Ports are opened on wgmesh only (see networking.firewall above).
      openFirewall = false;
      capSysAdmin = true;
    };
    # litellm = {
    #   enable = true;
    #   environmentFile = "";
    #   settings = {
    #     model_list = [
    #       {
    #         model_name = "github_copilot/gpt-4";
    #         litellm_params = {
    #           model = "github_copilot/gpt-4";
    #         };
    #       }
    #     ];
    #   };
    # };
    postgresql = {
      enable = true;
      package = pkgs.postgresql_18_jit;
      authentication = ''
        local all all trust
        host  all  all 0.0.0.0/0 scram-sha-256
      '';
      enableJIT = true;
      enableTCPIP = true;
      extensions =
        ps: with ps; [
          postgis
          pg_repack
          pg_cron
        ];
      settings = {
        log_connections = true;
        log_statement = "all";
        logging_collector = true;
        log_disconnections = true;
        log_destination = lib.mkForce "syslog";
        # shared_preload_libraries = "pg_cron";
        # "cron.database_name" = "postgres";
      };
      ensureUsers = [
        {
          name = "freeman.xiong";
          ensureDBOwnership = true;
          ensureClauses = {
            superuser = true;
          };
        }
      ];
      ensureDatabases = [ "freeman.xiong" ];
    };

    netbird.enable = true;
  };

  # Sunshine's NVENC encoder dlopen()s libcuda.so.1, which lives in
  # /run/opengl-driver/lib on NixOS. Without this on the user-service env,
  # CUDA fails to load and Sunshine silently falls back to libx264 (CPU).
  systemd.user.services.sunshine.environment.LD_LIBRARY_PATH = "/run/opengl-driver/lib";

  programs = {
    ydotool = {
      enable = true;
    };
    # Gaming: Wayland micro-compositor for fullscreen/scaling/tearing control
    # under niri, plus GameMode for on-demand CPU/GPU performance tuning.
    gamescope = {
      enable = true;
      capSysNice = true;
    };
    gamemode = {
      enable = true;
    };
    # clash-verge = {
    #   enable = true;
    # };
  };

  home-manager = {
    users = {
      "freeman.xiong" =
        let
          elementDesktop = pkgs.element-desktop.override {
            commandLineArgs = "--password-store=gnome-libsecret";
          };
          wechatHiDpi = pkgs.writeShellScriptBin "wechat" ''
            export QT_ENABLE_HIGHDPI_SCALING=1
            export QT_SCALE_FACTOR=''${WECHAT_SCALE_FACTOR:-1.5}
            exec ${pkgs.wechat}/bin/wechat "$@"
          '';
        in
        {
          home.packages = [
            elementDesktop
            wechatHiDpi
          ];

          xdg.mimeApps = {
            enable = true;
            defaultApplications = {
              "x-scheme-handler/element" = [ "element-desktop.desktop" ];
              "x-scheme-handler/io.element.desktop" = [ "element-desktop.desktop" ];
            };
          };

          xdg.dataFile."applications/wechat.desktop" = {
            text = ''
              [Desktop Entry]
              Type=Application
              Name=WeChat
              Comment=WeChat desktop client
              Exec=wechat %U
              Icon=${pkgs.wechat}/share/icons/hicolor/256x256/apps/wechat.png
              Categories=Network;InstantMessaging;
              StartupNotify=true
              Terminal=false
            '';
          };

          # Claude Code Remote Control: lets the Claude mobile app / claude.ai/code
          # drive sessions on this machine. Outbound HTTPS only, no listening
          # port; runs fine without a TTY. New sessions spawn in the working
          # directory, which must already be trusted (home dir is never
          # trusted, hence ~/Documents/github rather than %h).
          systemd.user.services.claude-remote-control = {
            Unit = {
              Description = "Claude Code remote control";
              After = [ "network-online.target" ];
            };

            Service = {
              Type = "simple";
              WorkingDirectory = "%h/Documents/github";
              ExecStart = "${
                config.home-manager.users."freeman.xiong".programs.claude-code.package
              }/bin/claude remote-control --name game";
              Restart = "always";
              RestartSec = 10;
            };

            Install = {
              WantedBy = [ "default.target" ];
            };
          };

          # Codex remote control lives in the ChatGPT desktop app (llm-agents
          # `chatgpt`, bundles Codex). Run it as a session service so the phone
          # can reach this machine without anyone opening the app first, and so
          # it comes back if it crashes or gets quit. niri imports
          # WAYLAND_DISPLAY/NIXOS_OZONE_WL into the user manager, which the
          # wrapper needs to pick the Wayland backend.
          systemd.user.services.chatgpt = {
            Unit = {
              Description = "ChatGPT desktop (Codex remote control)";
              After = [ "graphical-session.target" ];
              PartOf = [ "graphical-session.target" ];
            };

            Service = {
              # The home.packages wrapper (cli-development.nix patches it), not
              # the raw llm-agents build.
              ExecStart = "/etc/profiles/per-user/%u/bin/chatgpt";
              Restart = "always";
              RestartSec = 5;
            };

            Install = {
              WantedBy = [ "graphical-session.target" ];
            };
          };

          programs = {
            # eno1 lives on the office segment (see networkmanager.ensureProfiles
            # office-eno1, autoconnected at boot). officeoff swaps it to an
            # unsaved DHCP profile until the next reboot; officeon puts it back.
            zsh.initContent = ''
              function officeon {
                nmcli --wait 20 connection up office-eno1 >/dev/null || return 1
                echo "Office ON: eno1 10.171.150.103"
              }

              function officeoff {
                nmcli connection delete dhcp-eno1 >/dev/null 2>&1 || true
                nmcli connection add type ethernet ifname eno1 con-name dhcp-eno1 \
                  connection.autoconnect no save no >/dev/null || return 1
                nmcli --wait 20 connection up dhcp-eno1 >/dev/null || return 1
                echo "Office OFF: eno1 on DHCP until reboot"
              }
            '';

            waybar = {
              settings = {
                network = {
                  interface = "wlp4s0";
                };
              };
            };
          };
        };
    };
  };
}

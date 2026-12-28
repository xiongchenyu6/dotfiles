# mac-pro: M5 Max MacBook Pro, personal daily driver.
{
  config,
  ezModules,
  inputs,
  pkgs,
  ...
}:
{
  imports = [ ezModules.wgmesh ];

  environment.systemPackages = [
    # Packaged from upstream signed/notarized DMG + CLI zip (not in Homebrew);
    # systemPackages lets nix-darwin link Craft Anything.app into /Applications/Nix Apps.
    inputs.nix-craftapps.packages.${pkgs.stdenv.hostPlatform.system}.craft-anything
  ];

  nixpkgs.hostPlatform = "aarch64-darwin";
  nixpkgs.overlays = [
    (_: prev: {
      # Zed uses cargo-bundle on macOS. Nixpkgs' Cargo hook requires a
      # system AWS-LC, but cargo-bundle does not declare it.
      cargo-bundle = prev.cargo-bundle.overrideAttrs (old: {
        nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ prev.pkg-config ];
        buildInputs = (old.buildInputs or [ ]) ++ [ prev.aws-lc ];
      });
      # geos 3.14.1's unit-geom-Envelope test asserts that no FE_INVALID flag is
      # left set, which fails on macOS 27. Only a stray FP flag is wrong, not a
      # geometry result, so skip that one test and keep the rest.
      # Pulled in by pgcli (psycopg -> shapely -> geos).
      geos = prev.geos.overrideAttrs {
        checkPhase = ''
          runHook preCheck
          ctest --output-on-failure -j "$NIX_BUILD_CORES" -E '^unit-geom-Envelope$'
          runHook postCheck
        '';
      };
      # rustaceanvim's tests pull in codelldb and thus lldb, which fails to link
      # here (`xcrun: tool 'codesign' not found`). Nothing at runtime needs it.
      # The tests run in the Lua package that the Vim plugin wraps.
      vimPlugins = prev.vimPlugins.extend (
        _: _: {
          rustaceanvim = prev.neovimUtils.buildNeovimPlugin {
            luaAttr = prev.neovim-unwrapped.lua.pkgs.rustaceanvim.overrideAttrs {
              doCheck = false;
              nativeCheckInputs = [ ];
            };
          };
        }
      );
      # The wheel's metadata is named cmakelang, so the pname lookup always fails.
      # Used by cmake-language-server's tests.
      cmake-format = prev.cmake-format.overridePythonAttrs { dontCheckPythonMetadata = true; };
      # Both build with -Werror and trip over warnings new in the current clang /
      # libc++. Pulled in by ffmpeg-full and ueberzugpp respectively.
      vvenc = prev.vvenc.overrideAttrs (old: {
        env = old.env // {
          NIX_CFLAGS_COMPILE = "${old.env.NIX_CFLAGS_COMPILE} -Wno-error=deprecated-declarations";
        };
      });
      microsoft-gsl = prev.microsoft-gsl.overrideAttrs (old: {
        env = old.env // {
          NIX_CFLAGS_COMPILE = "${old.env.NIX_CFLAGS_COMPILE} -Wno-error";
        };
      });
    })
  ];
  system.darwinLabel = "gui";
  system.primaryUser = "freeman.xiong";

  # Static public resolvers: the DHCP DNS here is a China
  # Mobile resolver that NXDOMAINs brew cask hosts and breaks TLS to
  # itunes.apple.com, so `mas` (App Store installs) cannot even look apps up.
  networking = {
    hostName = "mac-pro";
    computerName = "mac-pro";
    localHostName = "mac-pro";
    knownNetworkServices = [ "Wi-Fi" ];
    dns = [
      "1.1.1.1"
      "8.8.8.8"
    ];
  };

  # Route-monitor recalculation would otherwise raise the tunnel MTU.
  networking.wg-quick.interfaces.wgmesh.mtu = 1280;

  homebrew = {
    # Declared so cleanup = "zap" keeps them.
    masApps = {
      Xcode = 497799835;
      WeChat = 836500024;
    };
    # Nextcloud's desktop clients (Files, Talk) are not in the App Store; the
    # casks track upstream releases. Calendar/Contacts go through the native apps.
    casks = [
      "baidunetdisk"
      "nextcloud"
      "nextcloud-talk"
      "obs"
      # Company NetBird: upstream's signed UI; its postflight installs the
      # daemon from the netbird formula as a launchd service. Log in once with
      # `netbird up --management-url <company>`.
      "netbirdio/tap/netbird-ui"
      # Orca AI agent IDE. Homebrew core's `orca` cask is plotly/orca, so use
      # upstream's tap-qualified cask.
      "stablyai/orca/orca"
    ];
    brews = [ "netbirdio/tap/netbird" ];
    # Homebrew refuses formulae from untrusted third-party taps.
    taps = [
      {
        name = "netbirdio/tap";
        trusted = true;
      }
      {
        name = "stablyai/orca";
        trusted = true;
      }
    ];
  };

  # brew bundle runs the netbird-ui postflight with `sudo -E` and no terminal.
  security.sudo.extraConfig = ''
    ${config.system.primaryUser} ALL=(root) NOPASSWD:SETENV: /Applications/Netbird\ UI.app/installer.sh
  '';

  # Stay awake on the charger so the mesh tunnel and ssh keep working; the
  # macOS default puts the laptop to sleep one minute after the display.
  # Battery behaviour is left at the default. The application firewall would
  # drop NetBird peers dialing in directly; brew's netbird is not Apple-signed.
  system.activationScripts.postActivation.text = ''
    pmset -c sleep 0
    if nb=$(readlink -f /opt/homebrew/bin/netbird); then
      /usr/libexec/ApplicationFirewall/socketfilterfw --add "$nb" >/dev/null
      /usr/libexec/ApplicationFirewall/socketfilterfw --unblockapp "$nb" >/dev/null
    fi
  '';

  ids.gids.nixbld = 350;
  users.users."freeman.xiong" = {
    createHome = true;
    description = "Freeman Xiong";
    isHidden = false;
    home = "/Users/freeman.xiong";
  };
}

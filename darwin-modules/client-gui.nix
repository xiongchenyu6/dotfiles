# macOS GUI services — fonts, Homebrew, PostgreSQL tools
{ config, pkgs, ... }:
{
  networking.applicationFirewall = {
    enable = true;
    enableStealthMode = true;
    allowSigned = true;
    allowSignedApp = true;
  };

  # `brew bundle` runs during activation without a terminal, but `mas` (App
  # Store installs) and pkg-based casks (nextcloud, zoom, squirrel) call sudo
  # for every install. SETENV because brew invokes the installer with `-E`.
  security.sudo.extraConfig = ''
    ${config.system.primaryUser} ALL=(root) NOPASSWD:SETENV: /opt/homebrew/bin/mas, /usr/sbin/installer
  '';

  fonts = {
    packages = with pkgs; [
      nerd-fonts.hack
      noto-fonts
      noto-fonts-cjk-sans
      noto-fonts-cjk-serif
    ];
  };

  # GUI apps, in order of preference: Mac App Store (masApps) when the app is
  # there, else a Homebrew cask, never nixpkgs. Both track upstream releases
  # faster than nixpkgs and avoid duplicating app bundles in /nix/store. The
  # Nix side stays the dev environment (CLI, toolchains, fonts).
  homebrew = {
    enable = true;
    brews = [ "mas" ]; # App Store CLI used by masApps
    masApps = {
      Slack = 803453959;
      Telegram = 747648890;
    };
    casks = [
      "google-chrome"
      "iterm2"
      "squirrel-app" # Rime input method; schema data in stow-managed/rime
      "bitwarden"
      "keepassxc"
      "discord"
      "zoom"
      "lark"
      "zotero"
      "rustdesk"
      "clash-verge-rev"
      "moonlight" # Sunshine client: stream from the game host
      "chatgpt"
      "claude"
      # Google AI Ultra: Gemini desktop, Drive storage, Antigravity
      "google-gemini"
      "google-drive"
      "antigravity"
      "antigravity-ide"
    ];
    global = {
      autoUpdate = true;
      brewfile = true;
    };
    onActivation = {
      autoUpdate = true;
      cleanup = "zap";
      # Keep false so `brew bundle` passes `--no-upgrade` and doesn't fail on
      # `mas` upgrades when the Mac App Store is switched to another region.
      upgrade = false;
    };
  };

  # Command-line tools only (psql, initdb, postgres); no server runs here.
  # The link is what services.postgresql added; initdb reads its templates there.
  environment = {
    systemPackages = [ pkgs.postgresql ];
    pathsToLink = [ "/share/postgresql" ];
  };
}

{ inputs, pkgs, ... }:
let
  # nixpkgs removed the `libdisplay-info_0_2` attribute (replaced by a throw
  # alias), but niri-flake's make-niri still declares it as a callPackage arg
  # with a version assert at function level — so merely constructing
  # `inputs.niri.packages.<sys>.niri-unstable` evaluates the throwing alias
  # (even `.override` can't be reached). Instead, rebuild the real 0.2.0 from
  # source (same src/hash the removed attribute used) and re-instantiate the
  # package set via niri-flake's exported make-package-set against a pkgs
  # where the alias points at it. Drop this once niri-flake removes the pin.
  libdisplay-info_0_2 = pkgs.libdisplay-info.overrideAttrs (_: {
    version = "0.2.0";
    src = pkgs.fetchFromGitLab {
      domain = "gitlab.freedesktop.org";
      owner = "emersion";
      repo = "libdisplay-info";
      rev = "0.2.0";
      hash = "sha256-6xmWBrPHghjok43eIDGeshpUEQTuwWLXNHg7CnBUt3Q=";
    };
  });
  niriPackages = inputs.niri.lib.internal.make-package-set (
    pkgs.extend (_: _: { inherit libdisplay-info_0_2; })
  );
in
{
  imports = [
    inputs.niri.nixosModules.niri
    ./lan-mouse.nix
  ];

  programs.niri = {
    enable = true;
    # Use niri-unstable (main) for `background-effect { xray ... }` and other
    # post-25.08 features. niri-flake's `niri-stable` is pinned to v25.08
    # which doesn't yet support background effects in window/layer rules.
    package = niriPackages.niri-unstable;
  };

  xdg = {
    portal = {
      enable = true;
      # The shipped *.portal files have UseIn= whitelists that don't include
      # "niri", so without explicit routing here, no backend implements
      # ScreenCast under XDG_CURRENT_DESKTOP=niri and Chrome/Firefox show no
      # window/screen options. niri-specific config overrides UseIn=.
      config = {
        common = {
          default = [ "gtk" ];
        };
        niri = {
          default = [
            "gnome"
            "gtk"
          ];
          # xdg-desktop-portal-gnome 46+ delegates FileChooser/AppChooser to
          # Nautilus (org.gnome.NautilusPortal). Without Nautilus installed,
          # the D-Bus name isn't activatable and every file picker fails with
          # "Delegated FileChooser call failed: The name is not activatable",
          # breaking Slack/Chromium uploads. Pin these to gtk.
          "org.freedesktop.impl.portal.FileChooser" = [ "gtk" ];
          "org.freedesktop.impl.portal.AppChooser" = [ "gtk" ];
          # xdg-desktop-portal-gnome advertises RemoteDesktop in gnome.portal
          # but does not export it without Mutter, causing backend call errors
          # and failed session closes when apps probe the RemoteDesktop portal.
          "org.freedesktop.impl.portal.RemoteDesktop" = [ "none" ];
          "org.freedesktop.impl.portal.ScreenCast" = [ "wlr" ];
          "org.freedesktop.impl.portal.Screenshot" = [ "wlr" ];
          "org.freedesktop.impl.portal.Secret" = [ "gnome-keyring" ];
        };
      };
      # Niri implements wlr-screencopy-v1 but is not wlroots-based, and
      # xdg-desktop-portal-gnome's ScreenCast needs Mutter. xdg-desktop-portal-wlr
      # is what actually serves Chrome/Firefox window-share requests under niri.
      wlr = {
        enable = true;
      };
      xdgOpenUsePortal = true;
      extraPortals = with pkgs; [
        xdg-desktop-portal-gtk
        xdg-desktop-portal-gnome
      ];
    };
    terminal-exec = {
      enable = true;
    };
    mime = {
      defaultApplications = {
        "text/html" = "google-chrome.desktop";
        "text/x-csharp" = [ "rider.desktop" ];
        "x-scheme-handler/http" = "google-chrome.desktop";
        "x-scheme-handler/https" = "google-chrome.desktop";
        "x-scheme-handler/about" = "google-chrome.desktop";
        "x-scheme-handler/unknown" = "google-chrome.desktop";
        "x-scheme-handler/claude" = "com.anthropic.Claude.desktop";
        # SSO login bounces back from the browser as bitwarden://sso-callback
        "x-scheme-handler/bitwarden" = "bitwarden.desktop";
      };
    };
  };
}

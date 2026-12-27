# Edit this configuration file to define what should be installed on
# your system.  Help is available in the configuration.nix(5) man page
# and in the NixOS manual (accessible by running ‘nixos-help’).
{
  pkgs,
  config,
  shares,
  lib,
  ...
}:
{
  sops.secrets."user/freeman/pass" = {
    neededForUsers = true;
  };

  users = {
    users = {
      "freeman.xiong" = {
        isNormalUser = true;
        description = "freeman.xiong";
        group = "users";
        uid = 1000;
        openssh.authorizedKeys.keys = [
          shares.users."freeman.xiong".pq-public-key
          shares.users."freeman.xiong".public-key
          shares.users."freeman.xiong".yubikey
          "ecdsa-sha2-nistp256 AAAAE2VjZHNhLXNoYTItbmlzdHAyNTYAAAAIbmlzdHAyNTYAAABBBJs7kCjPFf372r6JrSbJ3HcwKyisiOWY2jogSnJ03fCukRKFQVkTQeU7hthTFy8JdrwpQnR8spIdTkaKU9XbBR0="
          "ecdsa-sha2-nistp256 AAAAE2VjZHNhLXNoYTItbmlzdHAyNTYAAAAIbmlzdHAyNTYAAABBBPbPSfmkAdPMLgeGiURj+d/hWccfUh3x+RuHDpEwFTtbmxeFVV90guNH2QDB4N9gcnOlXmZkr+rxKgLoOLWhC/Y="
        ];
        shell = pkgs.zsh;
        hashedPasswordFile = lib.mkDefault config.sops.secrets."user/freeman/pass".path;
        home = "/home/freeman.xiong";
        extraGroups = [
          "networkmanager"
          "wheel"
          "video"
          "audio"
          "cdrom"
          "disk"
          "floppy"
          "dialout"
          "lp"
          "input"
          "podman"
          "docker"
          "tss"
          "libvirtd"
          "qemu-libvirtd"
          "kvm"
          "pulse"
          "pipewire"
          "systemd-journal"
          "adbusers"
          "plugdev"
          "ydotool"
        ];
      };
    };
  };
}

# Server CLI tier — extends cli-minimal with dev/ops tools
{
  config,
  pkgs,
  lib,
  inputs,
  ...
}:
let
  messaging = pkgs.callPackage ../packages/messaging-cli.nix { };
in
{
  home.packages = [
    inputs.xiongchenyu6.packages.${pkgs.stdenv.hostPlatform.system}.google-colab-cli
    pkgs.mosh
    pkgs.slackdump
    messaging.wacli
    messaging.tg
  ]
  ++
    lib.optionals
      (builtins.elem pkgs.stdenv.hostPlatform.system [
        "aarch64-darwin"
        "x86_64-linux"
        "aarch64-linux"
      ])
      [
        (pkgs.callPackage ../packages/agent-wechat.nix { })
      ];

  editorconfig = {
    enable = true;
    settings = {
      "*" = {
        indent_size = 2;
        end_of_line = "lf";
        insert_final_newline = true;
      };
      "*.{js,py}" = {
        charset = "utf-8";
      };
      "*.css" = {
        charset = "utf-8";
      };
      "*.{py,cpp,c,h,proto}" = {
        indent_style = "space";
        indent_size = 4;
      };

      "Makefile" = {
        indent_style = "tab";
      };
      "lib/**.js" = {
        indent_style = "space";
      };
      "{package.json,.travis.yml}" = {
        indent_style = "space";
      };
    };
  };

  services = {
    gpg-agent = {
      enable = true;
      enableExtraSocket = true;
      pinentry.package = lib.mkDefault pkgs.pinentry-curses;
      enableSshSupport = true;
      sshKeys = [
        # YubiKey 32087478 OpenPGP Authentication key (keygrip)
        "B68FCD72AC825180E7A69A6B0EC58850115D477E"
        # xiongchenyu6@gmail.com auth subkey 0x98DF58F5 (on disk, keygrip)
        "AB721FF9682FF07B88063C8FADEB89B859C7ACB1"
      ];
    };
  };

  programs = {
    readline = {
      enable = true;
    };

    bat = {
      enable = true;
    };

    nix-index = {
      enable = true;
    };

    topgrade = {
      enable = true;
      settings = {
        misc = {
          pre_sudo = false;
          first = [ "git_repos" ];
          only = [
            "system"
            "tldr"
          ];
        };
        linux = {
          nix_arguments = "--flake ${config.home.homeDirectory}/dotfiles";
        };
      };
    };

    gh = {
      enable = true;
      settings = {
        git_protocal = "ssh";
      };
    };

    script-directory = {
      enable = true;
      settings = {
        SD_ROOT = "${config.home.homeDirectory}/dotfiles/scripts";
        SD_EDITOR = "nvim";
        SD_CAT = "bat";
      };
    };
  };
}

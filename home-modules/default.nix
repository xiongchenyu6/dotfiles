{
  inputs,
  ezModules,
  pkgs,
  lib,
  config,
  osConfig,
  ...
}:
let
  hasNixOSTags = osConfig ? system && osConfig.system ? nixos && osConfig.system.nixos ? tags;
  hasGuiTag = hasNixOSTags && (builtins.elem "gui" osConfig.system.nixos.tags);
  isRoot = config.home.username == "root";
in
{
  imports =
    lib.attrValues {
      inherit (ezModules)
        zsh-minimal
        cli-minimal
        ;
    }
    ++ [
      inputs.sops-nix.homeManagerModules.sops
      inputs.impermanence.homeManagerModules.impermanence
      inputs.vast-cli.homeManagerModules.default
      inputs.xiongchenyu6.homeModules.cc-switch
    ]
    ++ (
      if hasGuiTag then
        [
          ezModules.nixos-integration
        ]
      else
        [ ]
    );

  sops = lib.mkIf (!isRoot) {
    defaultSopsFile = ../secrets/common.yaml;
    # sops-install-secrets rejects gnupgHome alongside ageKeyFile. Use the
    # personal post-quantum (ML-KEM-768 + X25519) age identity for activation.
    age.keyFile = "${config.xdg.configHome}/sops/age/keys.txt";
  };

  home = {
    packages = with pkgs; [
      home-manager
    ];
    # macOS sops looks under ~/Library/Application Support by default.
    sessionVariables.SOPS_AGE_KEY_FILE = lib.mkIf (
      !isRoot
    ) "${config.xdg.configHome}/sops/age/keys.txt";
  };
}

{ pkgs, lib, ... }:
let
  # Codex reads the same content: shared .codex/skills/* entries in the repo
  # are relative symlinks into .claude/. spec and resume-claude are Codex-only
  # entries; the reverse handoff, resume-codex, is in Claude's skill tree.
  # ~/.codex/skills stays a real directory (it holds manually-linked skills
  # too), so each skill is linked individually.
  codexSkills = [
    "asset-gen"
    "browser-automation"
    "game-balance-sim"
    "game-polish"
    "git-sync"
    "kiss-design"
    "long-task-babysit"
    "nixos-deploy"
    "nixos-disk-cleanup"
    "proxy-nodes"
    "resume-claude"
    "spec"
    "token-saving"
    "tui-automation"
  ];
  copilotSettingsMerge = pkgs.writeShellScript "copilot-settings-merge" ''
    set -euo pipefail
    settings="$HOME/.copilot/settings.json"
    mkdir -p "$HOME/.copilot"
    [[ -s "$settings" ]] || echo '{}' > "$settings"
    ${pkgs.jq}/bin/jq '.disabledSkills = ["docs", "import-memory"]' "$settings" > "$settings.tmp"
    mv -f "$settings.tmp" "$settings"
  '';
in
{
  home = {
    # ~/.copilot/settings.json is also written by Copilot itself (model, theme),
    # so merge our keys in instead of owning the file. docs/import-memory come
    # from claude.ai-synced skills and only work with Claude's own tools.
    activation.configureCopilotSettings = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      run ${copilotSettingsMerge}
    '';

    persistence."/home/freeman.xiong/dotfiles/stow-managed/" = {
      removePrefixDirectory = true;
      allowOther = false;
      directories = [
        #"config/.config/nvim"
        # Symlinks, not the default bindfs: a bindfs mount made during
        # activation is undone with `fusermount`, which systems with only
        # `fusermount3` do not have, so activation fails at boot.
        {
          directory = "password-store/.local/share/password-store";
          method = "symlink";
        }
        {
          directory = "rime/.local/share/fcitx5/rime";
          method = "symlink";
        }
        # Personal AI skills/prompts, maintained in the repo and linked into
        # ~/.claude so Claude Code picks them up in every project. Symlink
        # method (not bindfs) so edits in the repo are live immediately.
        {
          directory = "ai-skills/.claude/skills";
          method = "symlink";
        }
        {
          directory = "ai-skills/.claude/commands";
          method = "symlink";
        }
        # Copilot CLI no longer reads ~/.claude/skills; .copilot/skills in the
        # repo is a relative symlink to the same .claude/skills tree.
        {
          directory = "ai-skills/.copilot/skills";
          method = "symlink";
        }
        {
          directory = "ai-skills/.codex/prompts";
          method = "symlink";
        }
      ]
      ++ map (name: {
        directory = "ai-skills/.codex/skills/${name}";
        method = "symlink";
      }) codexSkills;
      files = [ "auth/.authinfo.gpg" ];
    };
  };
}

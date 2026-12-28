#!/usr/bin/env bash
# Adds a Google AI Studio API key to the config. The key is typed, not shown.
set -euo pipefail
umask 077
config=${1:-"$(dirname "$0")/data/config.yaml"}
if grep -q '^api-keys:' "$config"; then
	echo "$config already has upstream keys; edit it by hand." >&2
	exit 1
fi
read -rsp 'Gemini API key: ' key
echo
[[ $key =~ ^[A-Za-z0-9._-]{20,}$ ]] || {
	echo 'That does not look like an API key.' >&2
	exit 1
}
cat >>"$config" <<EOF

api-keys:
  gemini:
    - name: gemini
      base-url: "https://generativelanguage.googleapis.com"
      models: # alias = the name clients use
        - { name: "gemini-2.5-flash-lite", alias: "gemini-2.5-flash-lite" }
        - { name: "gemini-2.5-flash", alias: "gemini-2.5-flash" }
        - { name: "gemini-3-flash-preview", alias: "gemini-3-flash" }
        - { name: "gemini-4-argon", alias: "gemini-4-argon" }
        - { name: "gemini-4-argon", alias: "gemini-4-argon-low" }
      keys:
        - api-key: "$key"
EOF
echo 'Added. The gateway reloads the file by itself.'

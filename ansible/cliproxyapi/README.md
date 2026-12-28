# CLIProxyAPI

Deploys [CLIProxyAPI](https://github.com/router-for-me/CLIProxyAPI), an AI API
gateway in one container without a database. It can take the place of
`../sub2api` for one person. It has no user accounts, no limits per key and no
usage statistics.

```bash
cp inventory.example.ini inventory.ini   # set your host
ansible-playbook -i inventory.ini deploy-cliproxyapi.yml
```

No root is needed; the SSH user must be allowed to use Docker. The gateway
listens on `127.0.0.1:8317`. On the host, in `~/cliproxyapi`:

- **Client keys:** the list `access.api-keys` in `data/config.yaml`. Keys from
  sub2api can be used unchanged. The playbook never overwrites this file.
- **Google API key:** `./add-gemini-key.sh`
- **nginx:** `nginx-site.conf` is rendered for review and not installed. It
  publishes only `/v1/`, `/v1beta/` and sub2api's `/antigravity/v1beta/`.

The management API answers only on the host itself:

```bash
sed 's/.*/header = "X-Management-Key: &"/' management-key |
  curl -K - -H 'X-Forwarded-For: 127.0.0.1' http://127.0.0.1:8317/v8/management/config
```

The settings that make requests look like Claude Code or the Codex client are
switched off. To update, change the tag and digest in `vars/main.yml`.

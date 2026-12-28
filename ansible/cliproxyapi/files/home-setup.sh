#!/usr/bin/env bash
# Fills Home once with the gateway's keys, settings and logins, and prepares
# the gateway's access to Home. Does nothing if that is already done.
# Prints no key. The gateway itself changes only with "home.sh on".
set -euo pipefail
umask 077
cd "$(dirname "$(readlink -f "$0")")"
[ -s home/gateway.env ] && exit 0

both=(docker compose --env-file /dev/null -f docker-compose.yml -f docker-compose.home.yml)
mkdir -p home/data
[ -s home/management-key ] || openssl rand -hex 32 >home/management-key
: >home/gateway.env # the compose file names it
trap '[ -s home/gateway.env ] || rm -f home/gateway.env; rm -rf home/import' EXIT

if [ ! -e home/data/home.db ]; then
	rm -rf home/import
	mkdir -p home/import/auths
	find data/auths -maxdepth 1 -name '*.json' -exec cp -p {} home/import/auths/ \;
	python3 -I - <<'PY'
import re
text = open('data/config.yaml').read()
key = open('home/management-key').read().strip()
# Docker forwards from its own address, so Home sees no caller as local.
# The port is published on 127.0.0.1 only.
new = 'management:\n  allow-remote: true\n  secret-key: "%s"\n  disable-control-panel: false\n' % key
text, n = re.subn(r'(?m)^management:\n(?:[ #].*\n|\n)*', lambda _: new, text)
if n != 1:
    raise SystemExit('config.yaml has no management section')
text = re.sub(r'(?m)^  server-id:.*\n', '', text).replace('/data/auths', '/data/import/auths')
open('home/import/config.yaml', 'w').write(text)
PY
	mv home/import home/data/import
	trap '[ -s home/gateway.env ] || rm -f home/gateway.env; rm -rf home/data/import' EXIT
	"${both[@]}" run --rm --no-deps home /CLIProxyAPIHome/CLIProxyAPIHome \
		-config /data/import/config.yaml -import >/dev/null 2>home/import.log || {
		rm -f home/data/home.db*
		echo "The import failed, see home/import.log."
		exit 1
	}
	rm -f home/import.log
fi

"${both[@]}" up -d --no-deps home
python3 -I - "$("${both[@]}" port home 8327)" <<'PY'
import json, sys, time, urllib.request
key = open('home/management-key').read().strip()
for attempt in range(30):
    try:
        req = urllib.request.Request('http://%s/v8/management/certificates/clients' % sys.argv[1], method='POST',
                                     data=b'{"node_name": "gateway"}',
                                     headers={'Authorization': 'Bearer ' + key, 'Content-Type': 'application/json'})
        with urllib.request.urlopen(req, timeout=10) as r:
            token = json.load(r)['home_jwt']
        break
    except OSError:
        time.sleep(1)
else:
    sys.exit('Home does not answer.')
open('home/gateway.env', 'w').write('HOME_JWT=' + token + '\n')
PY
echo "Home is filled."

#!/usr/bin/env bash
set -euo pipefail

# Deploys the Cloudflare Worker that publishes the apex's /.well-known/matrix
# documents, so Matrix identifiers read @user:starslab.qzz.io while the
# homeserver itself runs on matrix.starslab.qzz.io.
#
# The apex is a Cloudflare Pages site this repository does not build, so the
# delegation is served by a Worker on a route scoped to that path prefix
# rather than by a file in the site. Everything else on the apex is untouched.
#
# Authentication uses the cf (Cloudflare CLI) login already on this machine
# (`cf auth login` when it has expired). The DNS-01 token in
# secrets/common.yaml cannot do this — it only carries Zone -> DNS -> Edit.
#
# The Worker is a single ES module with no imports, so nothing needs bundling:
# the script assembles cf's build output by hand (worker.config.json plus
# src/index.js) and deploys it with `cf deploy --prebuilt`. That keeps this
# repository free of a package.json and node_modules, which `cf build` would
# otherwise need for its Wrangler bundler.

ZONE_NAME="${ZONE_NAME:-starslab.qzz.io}"
WORKER_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)/ansible/tuwunel/well-known-worker"

usage() {
	echo "Usage: $0 [--dry-run]"
	echo "--dry-run resolves the account and checks the upload without deploying."
	echo "Deploys the Matrix well-known Worker to the apex of $ZONE_NAME."
	echo
	echo "Environment overrides: ZONE_NAME, CLOUDFLARE_ACCOUNT_ID"
}

if [[ "${1:-}" == "-h" || "${1:-}" == "--help" ]]; then
	usage
	exit 0
fi

DRY_RUN=false
[[ "${1:-}" == "--dry-run" ]] && DRY_RUN=true

for bin in cf jq; do
	command -v "$bin" >/dev/null || {
		echo "missing dependency: $bin" >&2
		exit 1
	}
done

# This Cloudflare login owns several accounts, so resolve the one holding the
# zone rather than making cf guess.
if [[ -z "${CLOUDFLARE_ACCOUNT_ID:-}" ]]; then
	CLOUDFLARE_ACCOUNT_ID="$(cf zones list --name "$ZONE_NAME" 2>/dev/null |
		jq -r '.[0].account.id // empty' 2>/dev/null || true)"
fi

[[ -n "$CLOUDFLARE_ACCOUNT_ID" ]] || {
	echo "could not resolve the account owning $ZONE_NAME." >&2
	echo "The cf login may have expired; run 'cf auth login'." >&2
	exit 1
}
export CLOUDFLARE_ACCOUNT_ID
echo "==> account $CLOUDFLARE_ACCOUNT_ID owns $ZONE_NAME"

# cf's Build Output Specification: a producer stamp, the Worker's config and
# its modules.
build="$(mktemp -d)"
trap 'rm -rf "$build"' EXIT
out="$build/.cloudflare/output/v1"
mkdir -p "$out/workers/default/bundle"
echo '{"producer":{"name":"cloudflare-matrix-delegation.sh","version":"1"},"buildContext":{"isPreview":false}}' >"$out/config.json"
cp "$WORKER_DIR/worker.config.json" "$out/workers/default/worker.config.json"
cp "$WORKER_DIR/src/index.js" "$out/workers/default/bundle/index.js"

if $DRY_RUN; then
	(cd "$build" && cf deploy --prebuilt --dry-run)
	exit 0
fi
(cd "$build" && cf deploy --prebuilt)

echo
echo "==> verifying"
for doc in server client; do
	url="https://$ZONE_NAME/.well-known/matrix/$doc"
	printf '%-52s %s\n' "$url" "$(curl -sL --max-time 15 "$url")"
done

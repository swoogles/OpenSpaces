#!/usr/bin/env bash
# First-time setup and redeploys for StickyIcky on Fly.io. Safe to re-run.
#
#   scripts/fly-setup.sh [app-name]      (default: the app in fly.toml)
#
# Needs: flyctl (logged in), and deploy.env filled in from deploy.env.example.
set -euo pipefail
cd "$(dirname "$0")/.."

die() { echo "error: $*" >&2; exit 1; }

FLY=$(command -v fly || command -v flyctl || true)
[[ -n "$FLY" ]] || die "flyctl not found. Install: brew install flyctl  (or https://fly.io/docs/flyctl/install/)"
"$FLY" auth whoami >/dev/null 2>&1 || die "not logged in to Fly. Run: $FLY auth login"

current_app=$(sed -n 's/^app = "\([^"]*\)".*/\1/p' fly.toml)
APP=${1:-$current_app}
if [[ "$APP" != "$current_app" ]]; then
  sed -i.bak "s/^app = \"$current_app\"/app = \"$APP\"/" fly.toml && rm -f fly.toml.bak
  echo "fly.toml: app set to $APP"
fi

# 1. App
if "$FLY" status --app "$APP" >/dev/null 2>&1; then
  echo "✓ Fly app $APP exists"
else
  echo "→ Creating Fly app $APP"
  "$FLY" apps create "$APP"
fi

# 2. Secrets from deploy.env
[[ -f deploy.env ]] || die "deploy.env not found. Copy deploy.env.example to deploy.env and fill it in."
# Pasted values often carry stray spaces or CRs; GitHub rejects a secret with them. Trim, and say so.
padded=$(grep -E '^[A-Z_]+=([[:space:]]|.*[[:space:]]$)' deploy.env | cut -d= -f1 | tr '\n' ' ' || true)
[[ -z "$padded" ]] || echo "⚠ Trimmed whitespace around: $padded(fix these in deploy.env)"
secrets=$(tr -d '\r' < deploy.env | grep -Ev '^[[:space:]]*(#|$)' | sed -E 's/^([A-Z_]+)=[[:space:]]*/\1=/; s/[[:space:]]+$//' | grep -Ev '^[A-Z_]+=$' || true)
for required in DATABASE_URL GITHUB_CLIENT_ID GITHUB_CLIENT_SECRET; do
  grep -q "^$required=" <<<"$secrets" || die "$required is missing or empty in deploy.env"
done
grep -q '^APP_BASE_URL=' <<<"$secrets" || secrets+=$'\n'"APP_BASE_URL=https://$APP.fly.dev"
echo "→ Setting secrets: $(cut -d= -f1 <<<"$secrets" | tr '\n' ' ')"
"$FLY" secrets import --app "$APP" --stage <<<"$secrets"

# 3. Deploy a single always-on machine (in-memory state must not be split across machines)
echo "→ Deploying (first build takes several minutes)"
"$FLY" deploy --app "$APP" --ha=false --build-arg GIT_SHA="$(git rev-parse HEAD)"
"$FLY" scale count 1 --app "$APP" --yes

base_url=$(sed -n 's/^APP_BASE_URL=//p' <<<"$secrets")
cat <<MSG

✓ Deployed: $base_url
  Version check:  curl -s $base_url/api/version

If this is the first deploy, register these URLs:
  GitHub OAuth app  "Authorization callback URL":  $base_url/callback
  Slack app (if used) "Redirect URLs":              $base_url/slack/callback
MSG

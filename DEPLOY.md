# Deploying OpenSpaces (Fly.io + Neon)

> **First time?** [SETUP-CHECKLIST.md](SETUP-CHECKLIST.md) lists every remaining step in order, with commands.

Production runs as **one always-on Fly.io machine** (Denver) with a **Neon** Postgres
database. Expected cost: about $4/month (Fly 512 MB machine; Neon free plan).

Why exactly one machine: WebSocket sessions, location sharing and the auto-scheduler
live in the server's memory. `fly.toml` disables auto-stop and the setup script deploys
with `--ha=false`. Don't scale it past one machine.

## First-time setup (about 20 minutes)

### 1. Accounts and tools
- Fly.io account, and `brew install flyctl`, then `fly auth login`.
  (Fly asks for a card even for small apps.)
- Neon account (free plan) at https://neon.com.

### 2. Database (Neon)
1. Create a project, region **US East or US West** (closest to Denver is fine either way).
2. Project → **Connect** → copy the connection string. It looks like
   `postgresql://neondb_owner:…@ep-….neon.tech/neondb?sslmode=require`.
   Use the **direct** (non-pooled) string: Flyway migrations need session features.

The schema, rooms and time slots are created automatically by Flyway migrations on the
first start. Nothing to import.

### 3. GitHub OAuth app (login)
GitHub → Settings → Developer settings → OAuth Apps → **New OAuth App**:
- Homepage URL: `https://<app>.fly.dev`
- Authorization callback URL: `https://<app>.fly.dev/callback`

`<app>` is the Fly app name (default `open-spaces`; pick another if Fly says it's taken).
Copy the Client ID and generate a Client Secret.

Keep your local-development OAuth app separate: an OAuth app has one callback host.

### 4. Secrets
```bash
cp deploy.env.example deploy.env
```
Fill in `DATABASE_URL`, `GITHUB_CLIENT_ID`, `GITHUB_CLIENT_SECRET`, and anything optional
(admins, Slack). `deploy.env` is git-ignored and excluded from the Docker build.

### 5. Deploy
```bash
scripts/fly-setup.sh            # or: scripts/fly-setup.sh my-app-name
```
It creates the app if needed, imports `deploy.env` as Fly secrets (adding
`APP_BASE_URL=https://<app>.fly.dev` unless you set one), builds the image on Fly's
builders, and deploys one machine. The first build takes several minutes.

### 6. Slack (optional)
If you use the Slack integration, add `https://<app>.fly.dev/slack/callback` to the
Slack app's **OAuth & Permissions → Redirect URLs**, and put the Slack values in
`deploy.env` before step 5 (or re-run the script after adding them).

## Redeploying
Re-run `scripts/fly-setup.sh`. It is idempotent: it re-imports secrets from `deploy.env`
and deploys the current working tree. `GET /api/version` reports the deployed commit.

## Day-to-day
| Task | Command |
|---|---|
| Logs | `fly logs` |
| Status / machine | `fly status` |
| Change one secret | `fly secrets set ADMIN_USERS=alice,bob` (restarts the app) |
| Shell on the machine | `fly ssh console` |
| Roll back | `fly releases`, then `fly deploy --image <previous image>` |

## Neon free plan: what to watch
- **Compute hours.** The free plan includes 100 CU-hours/month per project, which at
  the smallest size (0.25 CU) is about 400 hours awake. The database suspends after 5
  idle minutes; the app's connection pool drains to zero when idle so it can. If the
  database is awake all month (heavy, constant use), the free hours run out and Neon
  suspends it until the next month. Check usage in the Neon console; the Launch plan
  is usage-based if you outgrow it.
- **First query after idle** takes a moment while Neon wakes up.
- **Storage** is capped at 1 GB per project on the free plan, far more than this app uses.

## Building the image locally
```bash
docker build --build-arg GIT_SHA=$(git rev-parse HEAD) -t sticky-icky .
docker run --rm -p 8080:8080 --env-file deploy.env sticky-icky
```

## Going back to Heroku
See [ROLLBACK-HEROKU.md](ROLLBACK-HEROKU.md). `Procfile` and `system.properties` are kept for that.

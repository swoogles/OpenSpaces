# Setup checklist

Everything left to do by hand, in order. Steps 1–6 get production running (about 30 minutes).
Tick boxes as you go. Each step says whether you can hand it to Claude.

Already done on the Mac: `flyctl` is installed (Homebrew), and the Wiremap plugin is installed for Claude Code.

## Get production running

- [ ] **1. Fly login.** In a terminal on the Mac:
  ```bash
  fly auth login
  ```
  Approve in the browser that opens. No Fly account yet? Sign up on that page (a card is needed for the
  always-on machine; about $4/month).

- [ ] **2. Neon database.** At https://neon.com, create a project (region US East or US West).
  Project → **Connect** → copy the **direct** connection string (not the pooled one):
  `postgresql://…neon.tech/neondb?sslmode=require`. Nothing to import: the schema is created on first start.

- [ ] **3. GitHub OAuth app for production.** GitHub → Settings → Developer settings → OAuth Apps → New OAuth App:
  - Homepage URL: `https://open-spaces.fly.dev`
  - Authorization callback URL: `https://open-spaces.fly.dev/callback`

  Copy the Client ID; generate a Client Secret. (If Fly says `open-spaces` is taken in step 5, use the
  name you pick there in both URLs.)

- [ ] **4. Fill in `deploy.env`.**
  ```bash
  cd ~/Repositories/StickyIcky && cp deploy.env.example deploy.env && open -e deploy.env
  ```
  | Key | Value |
  |---|---|
  | `DATABASE_URL` | Neon string from step 2 (required) |
  | `GITHUB_CLIENT_ID`, `GITHUB_CLIENT_SECRET` | from step 3 (required) |
  | `MCP_TOKEN_SECRET` | `openssl rand -base64 48` (recommended: keeps MCP sign-ins across deploys) |
  | `ADMIN_USERS` | comma-separated GitHub logins; defaults to `swoogles` |
  | `EVENT_LATITUDE`, `EVENT_LONGITUDE` | the venue, for the `weather_forecast` MCP tool (optional) |
  | `SLACK_*` | only if you use the Slack integration (optional) |

  `deploy.env` is git-ignored and never goes into the Docker image.

- [ ] **5. Deploy.** Tell Claude "deploy.env is ready", or run it yourself:
  ```bash
  scripts/fly-setup.sh            # or: scripts/fly-setup.sh another-app-name
  ```
  It creates the Fly app, imports `deploy.env` as secrets, builds on Fly and starts one always-on
  machine. The first build takes several minutes.

- [ ] **6. Check it.**
  ```bash
  curl -s https://open-spaces.fly.dev/api/version     # prints the deployed commit
  ```
  Then open https://open-spaces.fly.dev on your phone and sign in with GitHub.

## Optional

- [ ] **Slack.** In the Slack app → OAuth & Permissions → Redirect URLs, add
  `https://open-spaces.fly.dev/slack/callback`. Put the `SLACK_*` values in `deploy.env` and re-run step 5.

- [ ] **Connect Claude to the app (MCP).** In claude.ai: Settings → Connectors → Add custom connector,
  URL `https://open-spaces.fly.dev/mcp`. It signs you in with GitHub (OpenSpaces shows a consent page
  first). ChatGPT's custom connectors work the same way. The GitHub sign-in reuses the OAuth app from
  step 3 at `/callback/mcp`, which GitHub accepts because it sits under the registered `/callback`.
  Try: "show me the schedule", "what's on my schedule?", "weather for the next 3 days".
  Claude Code can also use a GitHub token instead (see the README).

- [ ] **See it move: schedule chaos.** As an admin (`ADMIN_USERS`), ask your agent "turn on schedule
  chaos" (the `set_chaos` tool): one random schedule change every 10 seconds, so the schedule view, the
  live updates and the events all visibly react. "Turn off schedule chaos" stops it. Without an agent:
  ```bash
  curl -X POST -H "Authorization: Bearer $GITHUB_TOKEN" https://open-spaces.fly.dev/api/admin/schedule-chaos/toggle
  ```
  Admin endpoints need an admin's GitHub token; they refuse everyone else.

- [ ] **Deploy on every push to main** (GitHub Actions). Not set up; ask Claude when you want it. You
  would add `FLY_API_TOKEN` (from `fly tokens create deploy`) plus the `deploy.env` values as GitHub
  repository secrets.

## Pull requests to look at

- [ ] **#24** README note about the Wiremap PR comments. Ready to merge.
- [ ] **#18, #12, #6** are older and predate today's changes: the client/server message format, the Scala
  3.9 upgrade and the ticket binding all changed since. Expect conflicts; close or rebase each.

## Known follow-ups (no rush)

- **Phone download size:** the production client JS is about 15 MB.
- **`/ticket` status code:** it answers a bad token with 500 instead of 401.
- **Scala.js pins in `build.sbt`:** the client stays on ZIO 2.1.23 (newer versions break the first
  sync) and the optimized build skips the IR checker (zio-http 3.12 issue). Each has a note on when
  to undo it.
- **MCP token cache:** the GitHub token check caches logins, so a revoked token may keep working
  until the app restarts.
- **Going back to Heroku:** if Fly doesn't work out, see `ROLLBACK-HEROKU.md`.
- **Architecture map:** `wiremap/` is kept current by agents (`AGENTS.md`), and every PR gets a
  Wiremap comment.

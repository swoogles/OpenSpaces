# Handoff: StickyIcky (OpenSpaces), 2026-12-05

Read this, then `SETUP-CHECKLIST.md`. Everything below is on `main` (last commit before this file: `395bc54`).

## Right now: the first Fly deploy is up but not working

App **`openspaces`** (https://fly.io/apps/openspaces), deployed by hand from the Fly dashboard, not with
`scripts/fly-setup.sh`. Observed at 21:22–21:25 UTC:

| What | Seen | Expected (repo) |
|---|---|---|
| Secrets | **none set** | `DATABASE_URL`, `GITHUB_CLIENT_ID`, `GITHUB_CLIENT_SECRET`, `MCP_TOKEN_SECRET` (+ optional `ADMIN_USERS`, `EVENT_LATITUDE/LONGITUDE`, `SLACK_*`) |
| Health check `GET /api/version` | **critical** | passing |
| Logs | stop after the SLF4J notice; none of the app's own JSON log lines appear | "Flyway migrations completed", server listening |
| Memory | 256 MB | 512 MB (`fly.toml` `[[vm]]`) |
| App name / region | `openspaces` / `iad` | `open-spaces` / `den` in `fly.toml` (either is fine; keep them consistent) |

Likely cause: with no `DATABASE_URL` the app falls back to `localhost:5432` (dev defaults in
`DbConfig.fromEnv`), which doesn't exist on the machine, so startup hangs on the connection pool and
migrations and never binds port 8080. The missing GitHub secrets would fail next (`BackendAuth` reads
them with `orDie`). 256 MB is also tight for this JVM (a local run used ~344 MiB).

### Fix, in order

1. Decide the app name. To keep **`openspaces`**: `fly.toml` `app = "openspaces"` (the setup script does this:
   `scripts/fly-setup.sh openspaces`), and every URL below uses `openspaces.fly.dev`. Region: set
   `primary_region` to what you want (`iad` is fine).
2. Neon: create the project; copy the **direct** (non-pooled) connection string.
3. GitHub OAuth app (production): Homepage `https://openspaces.fly.dev`, callback
   `https://openspaces.fly.dev/callback`. (MCP sign-in also uses `/callback/mcp`, which GitHub accepts under
   `/callback`.)
4. `cp deploy.env.example deploy.env`; fill `DATABASE_URL`, `GITHUB_CLIENT_ID`, `GITHUB_CLIENT_SECRET`,
   `MCP_TOKEN_SECRET` (`openssl rand -base64 48`), optionally `ADMIN_USERS`, `EVENT_LATITUDE/LONGITUDE`.
   Claude must not read or write these values.
5. `scripts/fly-setup.sh openspaces`: imports `deploy.env` as secrets, deploys with `--ha=false`, scales to
   1 machine. It deploys from the repo's `fly.toml`, which also fixes memory (512 MB).
6. Verify: `curl -s https://openspaces.fly.dev/api/version` prints the commit; `fly logs --app openspaces`
   shows "Flyway migrations completed"; sign in at the site on a phone.
7. Then: claude.ai → Settings → Connectors → add `https://openspaces.fly.dev/mcp`; try "show me the
   schedule"; as an admin, "turn on schedule chaos" to watch the view update live.

Useful: `fly status --app openspaces`, `fly logs --app openspaces --no-tail`, `fly secrets list --app openspaces`
(names only), `fly ssh console --app openspaces`. `flyctl` is installed (Homebrew) and logged in.

## What was built this session (all merged to main, tests green)

- **Hosting**: Heroku → Fly.io + Neon (`Dockerfile`, `fly.toml`, `scripts/fly-setup.sh`, `DEPLOY.md`,
  `deploy.env.example`). Rollback guide: `ROLLBACK-HEROKU.md` (keep `Procfile`, `system.properties`).
- **Upgrade**: Scala 3.9, sbt 1.11.7, zio-http 3.12, zio-schema 1.9, neotype 0.7.2. Workarounds with notes in
  `build.sbt`: Scala.js pins ZIO 2.1.23 (2.1.24+ interrupts zio-http's browser client), and the optimized
  JS build skips the IR checker (zio-http 3.12 issue).
- **MCP server** at `/mcp` (`server/.../mcp/`, zio-http-mcp 0.16.2): tools `my_schedule`, `find_topics`,
  `list_topics`, `get_schedule`, `weather_forecast` (Open-Meteo), `list_activities`, `list_lightning_talks`,
  `list_hackathon_projects`, `show_schedule`, admin-only `set_chaos`; app-only `schedule_state`, `live_ticket`.
- **MCP Apps view** (`agentview/`, `mcp/ScheduleApp.scala`): `show_schedule` renders the web app's own
  `LinearScheduleView` + `styles.css` inside Claude/ChatGPT, live over the app's WebSocket; Markdown fallback.
- **MCP events** (`mcp/ScheduleEvents.scala`): `topic.schedule_changed`, `topic.proposed`, `activity.created`;
  poll, push and webhooks (in-memory subscriptions, ≤1 h between refreshes, ChatGPT dialect).
- **MCP OAuth** (`mcp/oauth/`): the app is its own OAuth 2.1 authorization server, GitHub as the login;
  DCR + CIMD, consent page bound to the browser, signed (not stored) tokens keyed by `MCP_TOKEN_SECRET`.
  GitHub tokens still work as bearer tokens.
- **Admin API locked down** (`auth/AdminGuard.scala`): every `/api/admin/*` needs an `ADMIN_USERS` GitHub
  token; user lists only for a verified admin.
- **Wiremap** architecture model in `wiremap/` (+ `conventions.md`); `AGENTS.md` asks agents to keep it
  current; `.github/workflows/wiremap.yml` comments each PR's architecture change.

## Open items

- **Untested in real hosts**: Claude/ChatGPT rendering of the view, OAuth connector sign-in, webhooks.
- **Admin screen buttons** (run/clear schedule, reload, approve, revoke) now send the user's token; not
  covered by browser tests. Try them after deploy. If the admin controls stay hidden, the auth-status check
  may need to refresh an expired GitHub token first.
- Open PR **#24** (README note), ready to merge. Older PRs **#18, #12, #6** predate today's changes; expect
  conflicts.
- Known: client JS ~15 MB (agent view 7.1 MB); `/ticket` returns 500 not 401 for a bad token; no per-token
  MCP revocation (remove approval, or rotate `MCP_TOKEN_SECRET`); webhook subscriptions lost on deploy.

## Working conventions (from the user)

- Merge tested work straight to main and push; no PRs needed unless a PR comment is the point.
- Never read or handle secret values; the user fills `deploy.env` and does logins.
- Present choices as tappable questions (user is often on a phone).
- No UI changes without a way to verify (browser tests + screenshots); the app is mobile-only (`AGENTS.md`).
- Full test run: `sbt -batch client/fastOptJS agentview/fastOptJS sharedCodeJVM/test sharedCodeJS/test
  "server/testOnly co.wtf.openspaces.*"` (build the JS bundles first; the browser tests use them).

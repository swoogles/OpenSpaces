# Going back to Heroku

Use this if Fly.io doesn't work out. The code runs on both hosts unchanged, so this is
account and config work only: no code changes and no data migration.

> **Untested on Heroku since the switch.** The previous Heroku account was deleted, so
> nothing below has been run against a new one. It mirrors how the app ran there
> before (Procfile + `system.properties`, sbt buildpack).

## What stays compatible (keep it that way)
- **`Procfile` and `system.properties`** stay in the repo. Fly ignores them; Heroku's
  sbt buildpack needs them.
- **sbt 2:** the build uses sbt 2, which stages the server under
  `target/out/jvm/scala-<scalaVersion>/server/universal/stage` (the Procfile points there; update
  it when `scalaVersion` changes). Check that the Heroku sbt buildpack supports sbt 2 before relying
  on it.
- **`DATABASE_URL`:** `DbConfig.parseDatabaseUrl` accepts Heroku's
  `postgres://user:pass@host:5432/db` and Neon's `postgresql://…?sslmode=require`.
  `DbConfigSpec` covers both.
- **`PORT`:** the server reads it, which Heroku sets.
- **Version:** `/api/version` uses `GIT_SHA`, falling back to Heroku's `HEROKU_SLUG_COMMIT`
  / `SOURCE_VERSION`.
- **Migrations** run on startup on any host.

If you change one of these, update this file.

## Steps (about 20 minutes)

1. **Account and CLI:** `brew install heroku/brew/heroku`, then `heroku login`.
2. **App:**
   ```bash
   heroku create <app-name>
   heroku buildpacks:set heroku/scala --app <app-name>
   ```
3. **Database.** Pick one:
   - **Keep Neon (recommended):** the data carries over, and there's nothing to set up.
     Use the same `DATABASE_URL` as on Fly.
   - **Heroku Postgres:** run
     `heroku addons:create heroku-postgresql:essential-0 --app <app-name>`.
     Heroku sets `DATABASE_URL` itself, so leave it out of the config below. The database
     starts empty; migrations create the schema. To keep the data, copy it over first:
     `pg_dump "$NEON_URL" | psql "$(heroku config:get DATABASE_URL -a <app-name>)"`.
4. **Config vars** from the same `deploy.env` that Fly uses. Change `APP_BASE_URL` to
   `https://<app-name>.herokuapp.com` (or the URL Heroku prints) and set the rest:
   ```bash
   heroku config:set --app <app-name> APP_BASE_URL=https://<app-name>.herokuapp.com
   heroku config:set --app <app-name> GITHUB_CLIENT_ID=… GITHUB_CLIENT_SECRET=… DATABASE_URL=…
   # plus ADMIN_USERS / SLACK_* if you use them
   ```
5. **Dyno type:** use **Basic** or better. Eco dynos sleep after 30 idle minutes, which drops
   every WebSocket session and the in-memory scheduler state. Run one dyno only, for the
   same reason as on Fly: `heroku ps:scale web=1 --app <app-name>`.
6. **Deploy:** `git push heroku main` (`heroku create` adds the `heroku` remote; otherwise
   run `heroku git:remote -a <app-name>`). The build runs `sbt stage`, which also builds the
   Scala.js client. If the build runs out of memory, set
   `heroku config:set SBT_OPTS="-Xmx3g -Xss4m"`.
7. **Callback URLs:** point the GitHub OAuth app's callback at
   `https://<app-name>.herokuapp.com/callback`, and if you use Slack, the Slack redirect at
   `…/slack/callback`. An OAuth app has one callback host, so only one host can work at a
   time. Create a second OAuth app to run both.
8. **Check:** `curl https://<app-name>.herokuapp.com/api/version` should print the commit.

## Shutting Fly down afterwards
Once Heroku is serving traffic, stop paying for Fly:
`fly scale count 0 --app openspaces`, or `fly apps destroy openspaces` for good.
The Fly files (`Dockerfile`, `fly.toml`, `scripts/fly-setup.sh`) can stay.

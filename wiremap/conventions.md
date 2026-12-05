# Wiremap conventions

- The topology is fly.toml with its Dockerfile and deploy.env.example; Procfile (Heroku rollback) and Caddyfile.dev (local development) are not part of it.
- The Postgres store set by DATABASE_URL has the id database-url.
- Fly's [http_service] exposes the entry point; it is not a via.
- The admin API served by open-spaces makes the operator actor.

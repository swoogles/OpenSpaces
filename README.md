Can we build an app for open spaces organization?

---

To run this locally:
```
~server/runReload
```

Production deployment (Fly.io + Neon): see [DEPLOY.md](DEPLOY.md). To move back to Heroku: [ROLLBACK-HEROKU.md](ROLLBACK-HEROKU.md).

### MCP server (read-only)

`/mcp` serves an MCP server ([zio-http-mcp](https://github.com/jamesward/zio-http-mcp)) so an
assistant can answer questions about the event. Its tools are `my_schedule` (what the token's
owner facilitates, is interested in, and has joined), `find_topics`, `list_topics`, `get_schedule`,
`list_activities`, `list_lightning_talks` and `list_hackathon_projects`; none of them change data.
Code: `server/src/main/scala/co/wtf/openspaces/mcp/OpenSpacesMcp.scala`.

`show_schedule` is also an [MCP Apps](https://github.com/modelcontextprotocol/ext-apps) view: hosts
that render views (Claude, ChatGPT) show the schedule with the web app's own components and
`styles.css` (`agentview/`, which reuses `client`'s `LinearScheduleView`); others get a Markdown
schedule with a link to the web app. The view is read-only, and live: it follows the app's WebSocket
with a ticket from the app-only `live_ticket` tool, like the web app does.

Admins also get `set_chaos` (schedule, full or hackathon chaos on or off), to watch it all react.
Every `/api/admin/*` endpoint requires an admin's GitHub token (`auth/AdminGuard.scala`).

It also serves MCP events (the `io.modelcontextprotocol/events` extension: poll, push, and webhooks
for signed-in callers, kept in memory for up to an hour between refreshes, ChatGPT's dialect included):
`topic.schedule_changed` (filterable by topic ids), `topic.proposed` and `activity.created`,
emitted from the same updates the WebSocket broadcasts (`mcp/ScheduleEvents.scala`).

Sign-in is OAuth 2.1 (the MCP authorization spec): the app is its own authorization server, with
GitHub as the login (`mcp/oauth/`), so claude.ai and ChatGPT custom connectors just need the URL
`https://openspaces.fly.dev/mcp`. Only approved users and admins get in. Tokens are signed with
`MCP_TOKEN_SECRET`, not stored. A GitHub token also works as a bearer token, e.g. for Claude Code
(a fine-grained personal access token with no permissions is enough):

```bash
claude mcp add --transport http openspaces https://openspaces.fly.dev/mcp --header "Authorization: Bearer $GITHUB_TOKEN"
```

---

Desirable Characteristics of the stickies

- Common, physical location for people to meet/discuss topics
- No training required for people to write an idea and throw it on the board

---

# Characteristics of the site

- Automatically synced for everyone
- Track interest in a topic
  - Highlight an overbooked time slot
- Automatically find a spot

---

# Don't make a digital version of stickies, unless it serves the UX

---

## Main Menu
- Submit a topic
- View topics
  - Express interest
  - Slot them in
- View schedule

---

#### Technical junk

Websockets client-side
https://laminext.dev/v/0.17.x/websocket

zio-http
https://github.com/zio/zio-http/tree/main/zio-http-example/src/main/scala/example

---

## Who are you?
- Name
  - Totally insecure, but should be saved to browser


## Submit a topic
- Form
  - Topic

## Schedule a topic
- Topic title needs to be visible
- Can we show rooms and time slots simultaneously, while remaining phone-friendly?

## Schedule a slot?
- Worth having this perspective, or can we use topic-based scheduling only?

## View Topics
- Highlight/filter based on whether or not you have expressed (dis)interest
- Live updates
  - This is an "optimization" that I consider critical to this being useful

## View Schedule
- Quick view of the days topics by default
  - This feels like one of the most important views
- Lock days that are too far in the future?
- Show intensity of interest visually
    - Could just be a count
  - Probably not color based, as that can be hard to see for some people

  ### Edit Schedule
  - Not sure if this is a distinct area, or a version of the View Schedule
  - 

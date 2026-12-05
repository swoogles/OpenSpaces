Anytime you are working in the frontend, remember that you are using strongly-typed ScalaJS.
Using dynamic JS stuff should be an absolute last resort.
Laminar is your ScalaJS UI framework of choice - stick to it.

This application is intended exclusively to be used on mobile devices.
Every UI element/behavior should look nice and obvious on a small screen.

The model that is being updated by websocket actions should ensure that everyone gets an accurate representation.

A change to the architecture (a service, job, store, channel or external system, a call or connection between them) also updates `wiremap/`: use the wiremap skill's Update mode, then run `wiremap check`.

Log failures so an agent can diagnose them from `fly logs --app openspaces --no-tail` alone, without asking anyone to reproduce:
- Every external call (GitHub, Slack, Neon, Open-Meteo, MCP clients) logs a failure with the stage that failed, the upstream HTTP status, and the upstream error code/reason, as structured JSON fields (`ZIO.logAnnotate`).
- Never turn a failed result into a placeholder (`"Not found"`, empty string) and carry on: fail right there with the real reason.
- Validate configuration at startup (`ConfigCheck`) and log each problem by variable name.
- Never log secret values, tokens or connection strings; their names, lengths and shapes are fine.

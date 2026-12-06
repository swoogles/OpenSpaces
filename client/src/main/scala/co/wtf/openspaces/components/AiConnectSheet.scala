package co.wtf.openspaces.components

import com.raquo.laminar.api.L
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.concurrent.ExecutionContext.Implicits.global

/** How to use OpenSpaces from Claude or ChatGPT: the MCP connector address, a copy button, and
  * three steps for each app. Opened from the 🤖 button in the header; a bottom sheet like
  * [[CreateSheet]], sharing its sheet styles.
  */
object AiConnectSheet:
  enum Host:
    case Claude, ChatGPT

  val open: Var[Boolean] = Var(false)

  /** The header button that opens the sheet. */
  def button(): HtmlElement =
    L.button(
      cls := "ai-connect-toggle",
      title := "Use OpenSpaces in Claude or ChatGPT",
      aria.label := "Use OpenSpaces in Claude or ChatGPT",
      "🤖",
      onClick --> (_ => open.set(true)),
    )

  private def steps(host: Host): List[Modifier[HtmlElement]] = host match
    case Host.Claude =>
      List(
        li("In Claude (app or claude.ai), open ", b("Settings → Connectors"), "."),
        li("Tap ", b("Add custom connector"), ", name it OpenSpaces and paste the address above."),
        li("Tap ", b("Connect"), " and sign in with GitHub. Then just ask."),
      )
    case Host.ChatGPT =>
      List(
        li("Open ", b("Settings → Apps & Connectors → Advanced"), " and turn on ", b("Developer mode"), " (Plus or Pro)."),
        li("In Apps & Connectors, tap ", b("Create"), ", name it OpenSpaces, paste the address and choose ", b("OAuth"), "."),
        li("In a new chat, tap ", b("+ → Developer mode → OpenSpaces"), " and sign in with GitHub."),
      )

  /** What to ask, and what it does. The prompts match the MCP tools' descriptions, so the model picks the right one. */
  private val commands: List[(String, String)] = List(
    "Show me the latest update" -> "One card with only the newest change (what moved, from where to where). It updates itself as changes happen.",
    "Show me the schedule live" -> "The whole schedule as it looks in the app, updating in real time.",
    "What am I signed up for?" -> "Your topics, votes, activities and talks.",
    "What's on the schedule tomorrow?" -> "Rooms and times, as text.",
    "Find topics about testing" -> "Searches proposed topics.",
    "What activities and lightning talks are there?" -> "Social plans and talk slots.",
    "Are my live views working?" -> "Checks that the views above are receiving and showing updates.",
  )

  def apply(): HtmlElement =
    val address = s"${dom.window.location.origin}/mcp"
    val host = Var(Host.Claude)
    val copied = Var(Option.empty[Boolean]) // Some(true) copied, Some(false) couldn't

    def copy(): Unit =
      dom.window.navigator.clipboard.writeText(address).toFuture.onComplete(result => copied.set(Some(result.isSuccess)))
      dom.window.setTimeout(() => copied.set(None), 2500)

    div(
      cls := "CreateSheet AiConnect",
      cls <-- open.signal.map(if _ then "CreateSheet--open AiConnect--open" else ""),
      div(cls := "CreateSheet-backdrop", onClick --> (_ => open.set(false))),
      div(
        cls := "CreateSheet-content",
        div(cls := "CreateSheet-handle"),
        div(
          cls := "CreateSheet-header",
          span(cls := "CreateSheet-title", "Use OpenSpaces in Claude or ChatGPT"),
          L.button(cls := "CreateSheet-closeBtn", aria.label := "Close", "✕", onClick --> (_ => open.set(false))),
        ),
        p(cls := "AiConnect-intro", "Ask an AI about the schedule, topics and your own sessions, or watch the schedule change live in the chat."),
        div(
          cls := "AiConnect-address",
          code(cls := "AiConnect-url", address),
          L.button(
            cls := "AiConnect-copy",
            child.text <-- copied.signal.map {
              case Some(true)  => "Copied ✓"
              case Some(false) => "Select & copy"
              case None        => "Copy"
            },
            onClick --> (_ => copy()),
          ),
        ),
        div(
          cls := "AiConnect-tabs",
          Host.values.toList.map { h =>
            L.button(
              cls := "AiConnect-tab",
              cls <-- host.signal.map(current => if current == h then "AiConnect-tab--active" else ""),
              h.toString,
              onClick --> (_ => host.set(h)),
            )
          },
        ),
        child <-- host.signal.map(h => ol(cls := "AiConnect-steps", steps(h))),
        div(
          cls := "AiConnect-try",
          div(cls := "AiConnect-tryLabel", "Things to ask"),
          commands.map { (prompt, what) =>
            div(
              cls := "AiConnect-command",
              cls := (if prompt.startsWith("Show me the latest update") then "AiConnect-command--featured" else ""),
              div(cls := "AiConnect-prompt", s"“$prompt”"),
              div(cls := "AiConnect-what", what),
            )
          },
        ),
      ),
    )

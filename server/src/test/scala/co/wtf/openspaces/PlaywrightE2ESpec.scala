package co.wtf.openspaces

import zio.*
import neotype.unwrap
import com.jamesward.ziohttp.mcp.{McpEventName, McpEventSignal}
import com.jamesward.ziohttp.mcp.client.{McpClientConfig, McpEventsClient}
import zio.test.*
import zio.test.Assertion.*
import zio.http.*
import com.microsoft.playwright.{Playwright, Browser, BrowserType, Page, BrowserContext}
import co.wtf.openspaces.auth.{AdminConfig, AuthenticatedTicketService}
import co.wtf.openspaces.discussions.{DiscussionState, DiscussionStore}

/** E2E tests using Playwright Java SDK with embedded server.
  *
  * Runs a full embedded server with WebSocket support, static files, and test auth.
  * Uses in-memory/no-op service implementations (no database required).
  * All within a single `sbt test` run.
  *
  * First time setup - install Playwright browsers:
  *   sbt "server/Test/runMain com.microsoft.playwright.CLI install chromium"
  *
  * Set HEADLESS=false for visible browser debugging
  * Set SKIP_E2E=true to skip these tests
  */
object PlaywrightE2ESpec extends ZIOSpecDefault:

  // Set SKIP_E2E=true to skip E2E tests (e.g., in CI without browsers)
  // First run: sbt "server/Test/runMain com.microsoft.playwright.CLI install chromium"
  val skipE2E: Boolean = sys.env.getOrElse("SKIP_E2E", "false").toBoolean

  val headless: Boolean = sys.env.getOrElse("HEADLESS", "true").toBoolean
  // Use a different port than 8080 (which may be in use by dev server)
  val testPort: Int = 18080

  // ============================================
  // Playwright Browser Layers
  // ============================================

  val playwrightLayer: ZLayer[Any, Throwable, Playwright] =
    ZLayer.scoped {
      ZIO.acquireRelease(
        ZIO.attemptBlocking(Playwright.create())
      )(pw => ZIO.attemptBlocking(pw.close()).orDie)
    }

  val browserLayer: ZLayer[Playwright, Throwable, Browser] =
    ZLayer.scoped {
      ZIO.serviceWithZIO[Playwright] { playwright =>
        ZIO.acquireRelease(
          ZIO.attemptBlocking {
            playwright.chromium().launch(
              new BrowserType.LaunchOptions()
                .setHeadless(headless)
                .setSlowMo(if headless then 0 else 100)
            )
          }
        )(browser => ZIO.attemptBlocking(browser.close()).orDie)
      }
    }

  // ============================================
  // Embedded Test Server (full WebSocket support)
  // ============================================

  /** Full test server with WebSocket, ticket routes, static files, and test auth.
    * Uses in-memory services (no database required).
    */
  type McpEnv = co.wtf.openspaces.mcp.OpenSpacesMcp.Env

  val embeddedServerLayer: ZLayer[BackendSocketApp & TicketRoutesApp & McpEnv & co.wtf.openspaces.mcp.ScheduleEvents & Client, Throwable, Unit] =
    ZLayer.scoped {
      for
        // Get WebSocket and ticket routes from services
        socketApp <- ZIO.service[BackendSocketApp]
        ticketRoutesApp <- ZIO.service[TicketRoutesApp]
        mcpEnv <- ZIO.environment[McpEnv]
        scheduleEvents <- ZIO.service[co.wtf.openspaces.mcp.ScheduleEvents]
        mcpOAuth <- ZIO.serviceWithZIO[Client](c => co.wtf.openspaces.mcp.oauth.McpOAuth.make(baseUrl, ("k" * 40).getBytes, co.wtf.openspaces.mcp.oauth.GitHubLogin.test("e2e-oauth-user"), c))

        // Test auth route - sets cookies for test users
        testAuthRoute = Routes(
          Method.GET / "api" / "test" / "auth" -> Handler.fromFunctionZIO { (req: zio.http.Request) =>
            val username = req.url.queryParams.queryParam("username").getOrElse("testuser")
            // Client expects access_token_expires_at in SECONDS (not milliseconds)
            val expiresAtSeconds = (java.lang.System.currentTimeMillis() / 1000) + (8 * 3600)
            ZIO.succeed(
              Response.ok
                .addHeader(Header.SetCookie(
                  Cookie.Response("github_username", username)
                    .copy(path = Some(Path.root), maxAge = Some(java.time.Duration.ofHours(8)))
                ))
                .addHeader(Header.SetCookie(
                  Cookie.Response("access_token", s"test_token_$username")
                    .copy(path = Some(Path.root), maxAge = Some(java.time.Duration.ofHours(8)))
                ))
                .addHeader(Header.SetCookie(
                  Cookie.Response("access_token_expires_at", expiresAtSeconds.toString)
                    .copy(path = Some(Path.root), maxAge = Some(java.time.Duration.ofHours(8)))
                ))
            )
          },
          // Stub /refresh endpoint - just return "refreshed" status
          Method.GET / "refresh" -> Handler.fromFunctionZIO { (_: zio.http.Request) =>
            ZIO.succeed(Response.json("""{"status":"refreshed"}"""))
          },
        )

        // Combine all routes: static files + test auth + WebSocket + ticket
        mcpRoutes = co.wtf.openspaces.mcp.OpenSpacesMcp.routes(baseUrl, mcpOAuth, Some(scheduleEvents.pollAndPush)).provideEnvironment(mcpEnv)
        allRoutes = StaticFileRoutes.routes ++ testAuthRoute ++ socketApp.socketRoutes ++ ticketRoutesApp.routes ++ mcpRoutes

        // Start server
        serverFiber <- Server
          .serve(allRoutes @@ Middleware.serveResources(Path.empty))
          .provide(Server.defaultWith(_.port(testPort)))
          .fork

        // Wait for server to be ready
        _ <- ZIO.attemptBlocking {
          var ready = false
          var attempts = 0
          while (!ready && attempts < 50) {
            try {
              val conn = new java.net.URL(s"http://localhost:$testPort/").openConnection()
              conn.setConnectTimeout(100)
              conn.connect()
              ready = true
            } catch {
              case _: Exception =>
                Thread.sleep(100)
                attempts += 1
            }
          }
          if (!ready) throw new Exception(s"Server failed to start on port $testPort")
        }

        _ <- ZIO.addFinalizer(serverFiber.interrupt)
      yield ()
    }

  // ============================================
  // Test Helpers
  // ============================================

  def withPage[A](test: Page => Task[A]): ZIO[Browser, Throwable, A] =
    ZIO.serviceWithZIO[Browser] { browser =>
      ZIO.scoped {
        for
          context <- ZIO.acquireRelease(
            ZIO.attemptBlocking {
              browser.newContext(
                new Browser.NewContextOptions()
                  .setViewportSize(390, 844)
              )
            }
          )(ctx => ZIO.attemptBlocking(ctx.close()).orDie)
          page <- ZIO.attemptBlocking {
                    val p = context.newPage()
                    p.setDefaultTimeout(30000) // fail a stuck browser call instead of hanging the suite
                    p
                  }
          result <- test(page)
        yield result
      }
    }

  // Use 127.0.0.1 instead of localhost so client uses window.location.origin
  // instead of hardcoded "http://localhost:8080"
  val baseUrl = s"http://127.0.0.1:$testPort"

  def authenticate(page: Page, username: String): Task[Unit] =
    ZIO.attemptBlocking {
      page.navigate(s"$baseUrl/api/test/auth?username=$username")
    }.unit

  def goToApp(page: Page): Task[Unit] =
    ZIO.attemptBlocking {
      page.navigate(baseUrl)
      // Wait for static content to load
      page.waitForLoadState()
    }.unit

  // ============================================
  // Retry Helpers
  // ============================================

  /** Retry a condition check with short intervals until it passes or times out.
    * Much faster than fixed Thread.sleep since it returns as soon as condition is met.
    */
  def waitUntil(
    page: Page,
    condition: String => Boolean,
    description: String,
    maxDuration: Duration = 10.seconds,
    interval: Duration = 100.millis,
  ): Task[String] =
    ZIO
      .attemptBlocking {
        val content = page.content()
        if condition(content) then content
        else throw new Exception(s"Condition not met: $description")
      }
      .retry(Schedule.spaced(interval) && Schedule.upTo(maxDuration))
      .mapError(e => new Exception(s"Timeout waiting for: $description", e))

  /** Wait for an element to appear and return it. */
  def waitForElement(
    page: Page,
    selector: String,
    timeout: Duration = 10.seconds,
  ): Task[com.microsoft.playwright.ElementHandle] =
    ZIO.attemptBlocking {
      page.waitForSelector(
        selector,
        new com.microsoft.playwright.Page.WaitForSelectorOptions()
          .setTimeout(timeout.toMillis.toDouble),
      )
    }

  /** Click an element, with retry if needed. */
  def clickElement(
    page: Page,
    selector: String,
    timeout: Duration = 5.seconds,
  ): Task[Unit] =
    ZIO
      .attemptBlocking {
        val element = page.locator(selector)
        element.click()
      }
      .retry(Schedule.spaced(100.millis) && Schedule.upTo(timeout))

  // ============================================
  // Tests
  // ============================================

  override def spec = suite("Playwright E2E")(
    test("the MCP Apps schedule view renders the app's schedule inside a sandboxed host frame") {
      withPage { page =>
        for
          // Same origin as /mcp, as a host's own page would be for its MCP client.
          _ <- ZIO.attemptBlocking(page.navigate(s"$baseUrl/manifest.webmanifest"))
          _ <- ZIO.attemptBlocking(page.setContent(McpAppsHost.page))
          frame <- ZIO.attemptBlocking {
            val view = page.frameLocator("#view")
            view.locator(".LinearScheduleView .LinearRoomSlot").first().waitFor()
            view
          }
          rendered <- ZIO.attemptBlocking(frame.locator(".AgentView").innerText())
          calls <- ZIO.attemptBlocking(page.evaluate("window.hostLog.filter(m => m.startsWith('tools/call:') && m !== 'tools/call:report_view_status').join(',')").toString)
          log <- ZIO.attemptBlocking(page.evaluate("window.hostLog.join(',')").toString)
          _ <- ZIO.attemptBlocking(page.screenshot(new Page.ScreenshotOptions().setPath(java.nio.file.Paths.get("target/agentview-e2e.png")).setFullPage(true)))
        yield assertTrue(
          rendered.contains("OpenSpaces schedule"),
          rendered.contains(DiscussionState.exampleWithDiscussions.data.values.filter(_.roomSlot.isDefined).head.topic.unwrap),
          log.startsWith("ui/initialize,ui/notifications/initialized,"), // nothing before the handshake
          calls == "tools/call:schedule_state,tools/call:live_ticket", // then only status reports
        )
      }
    },
    test("an MCP subscriber gets activity.created when someone creates an activity in the web app") {
      val description = "E2E events: sunrise snowshoe"
      ZIO.scoped {
        for
          client   <- McpEventsClient.connect(
                        McpClientConfig(s"$baseUrl/mcp", headers = Headers(Header.Authorization.Bearer("test_token_mcp-subscriber"))),
                      )
          received <- client
                        .subscribe(McpEventName("activity.created"), zio.json.ast.Json.Obj())
                        .collect { case McpEventSignal.Event(e) => e.data }
                        .filter(_.asObject.flatMap(_.get("description")).contains(zio.json.ast.Json.Str(description)))
                        .take(1)
                        .runCollect
                        .fork
          _        <- ZIO.sleep(500.millis) // let the subscription start
          _        <- withPage { page =>
                        for
                          _ <- authenticate(page, "e2e-events-user")
                          _ <- goToApp(page)
                          _ <- waitForElement(page, ".BottomNav", 15.seconds)
                          _ <- waitUntil(page, _.contains("BottomNav-tab--create"), "plus button", maxDuration = 5.seconds)
                          _ <- clickElement(page, ".BottomNav-tab--create")
                          _ <- waitForElement(page, ".CreateSheet--open", 5.seconds)
                          _ <- clickElement(page, ".CreateSheet-typeBtn:has-text('Activity')")
                          _ <- waitForElement(page, ".CreateSheet-form", 5.seconds)
                          _ <- ZIO.attemptBlocking {
                                 page.locator(".CreateSheet-input[type='text']").fill(description)
                                 val when = java.time.LocalDateTime.now().plusDays(1).withHour(7).withMinute(0)
                                 page.locator(".CreateSheet-input[type='datetime-local']")
                                   .fill(when.format(java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm")))
                               }
                          _ <- clickElement(page, ".CreateSheet-submitBtn:has-text('Create Activity')")
                        yield ()
                      }
          events   <- received.join.timeoutFail(new Exception("no activity.created event"))(15.seconds)
          creator   = events.head.asObject.flatMap(_.get("creator"))
        yield assertTrue(events.size == 1, creator.contains(zio.json.ast.Json.Str("e2e-events-user")))
      }
    },
    test("the MCP Apps view updates live: an activity created in the web app appears in it") {
      val description = "E2E live: moonlight ski tour"
      ZIO.serviceWithZIO[Browser] { browser =>
      withPage { viewPage =>
        for
          _ <- ZIO.attemptBlocking(viewPage.navigate(s"$baseUrl/manifest.webmanifest"))
          _ <- ZIO.attemptBlocking(viewPage.setContent(McpAppsHost.page))
          view = viewPage.frameLocator("#view")
          _ <- ZIO.attemptBlocking(view.locator(".AgentView-live").waitFor()) // the socket is connected
          _ <- withPage { appPage =>
                 for
                   _ <- authenticate(appPage, "e2e-live-user")
                   _ <- goToApp(appPage)
                   _ <- waitForElement(appPage, ".BottomNav", 15.seconds)
                   _ <- waitUntil(appPage, _.contains("BottomNav-tab--create"), "plus button", maxDuration = 5.seconds)
                   _ <- clickElement(appPage, ".BottomNav-tab--create")
                   _ <- waitForElement(appPage, ".CreateSheet--open", 5.seconds)
                   _ <- clickElement(appPage, ".CreateSheet-typeBtn:has-text('Activity')")
                   _ <- waitForElement(appPage, ".CreateSheet-form", 5.seconds)
                   _ <- ZIO.attemptBlocking {
                          appPage.locator(".CreateSheet-input[type='text']").fill(description)
                          val when = java.time.LocalDateTime.now().plusDays(1).withHour(21).withMinute(0)
                          appPage.locator(".CreateSheet-input[type='datetime-local']")
                            .fill(when.format(java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm")))
                        }
                   _ <- clickElement(appPage, ".CreateSheet-submitBtn:has-text('Create Activity')")
                 yield ()
               }.provideEnvironment(ZEnvironment(browser))
          shown <- ZIO.attemptBlocking {
                     view.locator(s"text=$description").first().waitFor()
                     view.locator(".AgentView").innerText()
                   }
          calls <- ZIO.attemptBlocking(viewPage.evaluate("window.hostLog.filter(m => m.startsWith('tools/call:') && m !== 'tools/call:report_view_status').join(',')").toString)
        yield assertTrue(shown.contains(description), calls == "tools/call:schedule_state,tools/call:live_ticket") // no polling
      }
      }
    },
    test("show_latest_update replaces its card with each live change, and get_view_diagnostics says LIVE") {
      // What an agent would do: chaos makes changes, the view shows the latest, diagnostics confirm it.
      def diagnostics(page: Page): Task[String] =
        ZIO.attemptBlocking(page.evaluate(
          "window.mcp('tools/call', { name: 'get_view_diagnostics', arguments: {} }).then(r => JSON.stringify(r.result.structuredContent))",
        ).toString)
      ZIO.serviceWithZIO[SessionService] { sessions =>
      val chaos = sessions.randomScheduleAction.repeatUntil(_.nonEmpty)
      withPage { page =>
        for
          _      <- ZIO.attemptBlocking(page.navigate(s"$baseUrl/manifest.webmanifest"))
          _      <- ZIO.attemptBlocking(page.setContent(McpAppsHost.pageFor("ui://openspaces/latest-update")))
          view    = page.frameLocator("#view")
          _      <- ZIO.attemptBlocking(view.locator(".AgentView-live").waitFor())
          _      <- chaos
          first  <- ZIO.attemptBlocking { view.locator(".LatestUpdate-card").waitFor(); view.locator(".LatestUpdate-card").getAttribute("data-seq") }
          _      <- chaos
          second <- ZIO.attemptBlocking {
                      view.locator(s".LatestUpdate-card:not([data-seq='$first'])").waitFor()
                      view.locator(".LatestUpdate-card").getAttribute("data-seq")
                    }
          shown  <- ZIO.attemptBlocking(view.locator(".LatestUpdate").innerText())
          _      <- ZIO.attemptBlocking(page.screenshot(new Page.ScreenshotOptions().setPath(java.nio.file.Paths.get("target/latest-update-e2e.png")).setFullPage(true)))
          // The view reports every 2 s when something changed; give it time to report the second change.
          report <- diagnostics(page).repeatUntil(_.contains("LIVE")).timeoutFail(new Exception("diagnostics never said LIVE"))(15.seconds)
          calls  <- ZIO.attemptBlocking(page.evaluate("window.hostLog.filter(m => m.startsWith('tools/call:') && m !== 'tools/call:report_view_status').join(',')").toString)
          context <- ZIO.attemptBlocking(page.evaluate("JSON.stringify(window.modelContext || null)").toString)
        yield assertTrue(
          second.toLong > first.toLong,
          List("Moved", "Swapped", "Scheduled", "Unscheduled").exists(shown.contains),
          shown.toLowerCase.contains("before"), shown.toLowerCase.contains("after"),
          calls == "tools/call:live_ticket", // the changes arrive without tool calls
          report.contains("\"view\":\"latest\""), report.contains("\"socket\":\"open\""),
          context.contains("OpenSpaces latest view"), // the native MCP Apps channel to the model
        )
      }
      }
    },
    test("the header's 🤖 button opens how to use OpenSpaces in Claude or ChatGPT, with the connector address") {
      withPage { page =>
        for
          _       <- authenticate(page, "e2e-ai-connect-user")
          _       <- goToApp(page)
          _       <- waitForElement(page, ".BottomNav", 15.seconds)
          // The test server doesn't serve /api/auth/status, so the client shows every user the
          // pending-access banner, which covers the header in production only for pending users.
          _       <- ZIO.attemptBlocking(page.addStyleTag(new Page.AddStyleTagOptions().setContent(".PendingApprovalBanner { display: none !important; }")))
          _       <- clickElement(page, ".ai-connect-toggle")
          _       <- waitForElement(page, ".AiConnect--open", 5.seconds)
          claude  <- ZIO.attemptBlocking { page.waitForTimeout(400); page.locator(".AiConnect .CreateSheet-content").innerText() }
          _       <- ZIO.attemptBlocking(page.screenshot(new Page.ScreenshotOptions().setPath(java.nio.file.Paths.get("target/ai-connect-claude.png"))))
          _       <- clickElement(page, ".AiConnect-tab:has-text('ChatGPT')")
          chatgpt <- ZIO.attemptBlocking(page.locator(".AiConnect-steps").innerText())
          _       <- ZIO.attemptBlocking(page.screenshot(new Page.ScreenshotOptions().setPath(java.nio.file.Paths.get("target/ai-connect-chatgpt.png"))))
          _       <- clickElement(page, ".AiConnect .CreateSheet-closeBtn")
          closed  <- ZIO.attemptBlocking { page.waitForTimeout(400); page.locator(".AiConnect--open").count() }
        yield assertTrue(
          claude.contains(s"$baseUrl/mcp"),
          claude.contains("Add custom connector"),
          claude.contains("Show me the latest update"),
          chatgpt.contains("Developer mode"),
          closed == 0,
        )
      }
    },
    test("server starts and serves index.html") {
      withPage { page =>
        for
          _ <- goToApp(page)
          result <- ZIO.attemptBlocking {
            val title = page.title()
            val content = page.content()
            title.nonEmpty || content.contains("html")
          }
        yield assertTrue(result)
      }
    },

    test("test auth sets cookies") {
      withPage { page =>
        for
          _ <- authenticate(page, "e2e-test-user")
          result <- ZIO.attemptBlocking {
            import scala.jdk.CollectionConverters.*
            val cookies = page.context().cookies().asScala.toList
            val hasGithubUsername = cookies.exists(_.name == "github_username")
            val hasAccessToken = cookies.exists(_.name == "access_token")
            hasGithubUsername && hasAccessToken
          }
        yield assertTrue(result)
      }
    },

    test("static files are served") {
      withPage { page =>
        for
          // Check the response itself: reading a multi-megabyte bundle back through page.content() can stall Playwright.
          response <- ZIO.attemptBlocking {
            val r = page.navigate(s"$baseUrl/client-fastopt.js")
            (r.status(), Option(r.headers().get("content-type")).getOrElse(""))
          }
        yield assertTrue(response._1 == 200, response._2.contains("javascript"))
      }
    },

    test("ticket endpoint is accessible from browser JS") {
      withPage { page =>
        for
          _ <- authenticate(page, "ticket-test-user")
          _ <- goToApp(page)
          result <- ZIO.attemptBlocking {
            // Wait for page to load
            page.waitForSelector(".BottomNav",
              new com.microsoft.playwright.Page.WaitForSelectorOptions().setTimeout(10000))

            // Fetch /ticket from the browser the way the client does: with the user's own access token.
            // A made-up token must not get a ticket, since tickets are bound to the token's owner.
            val jsResult = page.evaluate("""
              (async () => {
                const cookie = name =>
                  document.cookie.split('; ').find(c => c.startsWith(name + '='))?.split('=')[1] ?? '';
                const ticketWith = async token => {
                  const response = await fetch('/ticket', { headers: { 'Authorization': token } });
                  return { ok: response.ok, body: await response.text() };
                };
                const own = await ticketWith(cookie('access_token'));
                const bogus = await ticketWith('Bearer not-a-real-token');
                return { ownOk: own.ok, ownHasUuid: own.body.includes('uuid'), bogusOk: bogus.ok };
              })()
            """).asInstanceOf[java.util.Map[String, Any]]
            (
              jsResult.get("ownOk") == true && jsResult.get("ownHasUuid") == true,
              jsResult.get("bogusOk") == false,
            )
          }
          (ownTokenGetsTicket, bogusTokenRefused) = result
        yield assertTrue(ownTokenGetsTicket, bogusTokenRefused)
      }
    },

    test("authenticated user receives WebSocket state and UI renders server data") {
      withPage { page =>
        for
          // Authenticate as test user
          _ <- authenticate(page, "e2e-ws-test-user")

          // Navigate to app - this triggers WebSocket connection and state sync
          // The client connects to /discussions WebSocket, fetches ticket, sends it,
          // and receives StateReplace messages which populate the UI
          _ <- goToApp(page)

          // Wait for the bottom navigation bar to appear - this indicates:
          // 1. User is authenticated (cookies were set)
          // 2. JavaScript has loaded and executed
          // 3. WebSocket connection established and initial state received
          // The BottomNav only renders when hasAuthCookies is true
          _ <- waitForElement(page, ".BottomNav", 15.seconds)

          // Wait for server data to appear in the UI (retries until condition met)
          // These are discussion topics from DiscussionState.exampleWithDiscussions
          content <- waitUntil(
            page,
            condition = { content =>
              val hasContinuousDeploymentTopic = content.contains("Continuous Deployment")
              val hasEmotionalEnergyTopic = content.contains("emotional energy") || content.contains("Managing emotional")
              val hasCoffeeTopic = content.contains("great cup") || content.contains("coffee")
              hasContinuousDeploymentTopic || hasEmotionalEnergyTopic || hasCoffeeTopic
            },
            description = "server-seeded discussion topics to appear",
            maxDuration = 20.seconds, // the first sync can be slow while the whole suite runs in one JVM
          )

          // Verify UI elements are present
          result = content.contains("BottomNav") && content.contains("TopicCard")
        yield assertTrue(result)
      }
    },

    test("user can vote on topic and see vote count increment") {
      withPage { page =>
        for
          // Authenticate as a user who is NOT a facilitator of any sample topic
          // Sample topics are facilitated by: Bill, Emma, John
          _ <- authenticate(page, "e2e-voter-user")
          _ <- goToApp(page)

          // Wait for Topics view to load with topic cards
          _ <- waitForElement(page, ".BottomNav", 15.seconds)
          _ <- clickElement(page, ".BottomNav-tab:has-text('Topics')")
          _ <- waitForElement(page, ".TopicCard", 10.seconds)

          // Verify no topic has "interested" state yet (user hasn't voted)
          beforeContent <- ZIO.attemptBlocking(page.content())
          _ <- ZIO.when(beforeContent.contains("TopicCard--interested")) {
            ZIO.fail(new Exception("Topic already shows interested state before voting"))
          }

          // Find the first topic card and perform a swipe right gesture to vote "Interested"
          // SwipeableCard requires dragging past 35% of card width
          _ <- ZIO.attemptBlocking {
            val topicCard = page.locator(".TopicCard").first()
            topicCard.waitFor()
            val box = topicCard.boundingBox()
            val startX = box.x + box.width * 0.3
            val startY = box.y + box.height / 2
            val endX = box.x + box.width * 0.85 // Drag right past threshold

            // Simulate mouse drag for swipe
            page.mouse().move(startX, startY)
            page.mouse().down()
            page.mouse().move(endX, startY, new com.microsoft.playwright.Mouse.MoveOptions().setSteps(10))
            page.mouse().up()
          }

          // Wait for vote to be registered - card should now show "interested" state
          // This indicates the vote was sent to server and state was updated
          _ <- waitUntil(
            page,
            condition = { content =>
              content.contains("TopicCard--interested") ||
              content.contains("vote-celebrating") ||
              content.contains("VoteIndicator--interested")
            },
            description = "vote to be registered (card shows interested state)",
            maxDuration = 10.seconds,
          )
        yield assertCompletes
      }
    },

    test("user can create activity via plus button and see it in schedule") {
      val activityDescription = "E2E Test Hike to Mountain Peak"

      withPage { page =>
        for
          // Authenticate as test user
          _ <- authenticate(page, "e2e-activity-test-user")
          _ <- goToApp(page)

          // Wait for bottom nav (indicates app is ready and WebSocket connected)
          _ <- waitForElement(page, ".BottomNav", 15.seconds)

          // Wait for WebSocket to be ready (connection status indicator or just a brief moment)
          _ <- waitUntil(
            page,
            _.contains("BottomNav-tab--create"),
            "plus button to be clickable",
            maxDuration = 5.seconds,
          )

          // Click the plus button to open CreateSheet
          _ <- clickElement(page, ".BottomNav-tab--create")

          // Wait for CreateSheet to open
          _ <- waitForElement(page, ".CreateSheet--open", 5.seconds)

          // Click Activity type button
          _ <- clickElement(page, ".CreateSheet-typeBtn:has-text('Activity')")

          // Wait for form to appear
          _ <- waitForElement(page, ".CreateSheet-form", 5.seconds)

          // Fill in the activity form
          _ <- ZIO.attemptBlocking {
            // Fill description
            val descInput = page.locator(".CreateSheet-input[type='text']")
            descInput.fill(activityDescription)

            // Set time to tomorrow at 2pm
            val timeInput = page.locator(".CreateSheet-input[type='datetime-local']")
            val tomorrow = java.time.LocalDateTime.now().plusDays(1).withHour(14).withMinute(0)
            val formatted = tomorrow.format(java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm"))
            timeInput.fill(formatted)
          }

          // Click Create Activity button
          _ <- clickElement(page, ".CreateSheet-submitBtn:has-text('Create Activity')")

          // Wait for CreateSheet to close (indicates successful creation)
          _ <- waitUntil(
            page,
            content => !content.contains("CreateSheet--open"),
            "CreateSheet to close after activity creation",
            maxDuration = 5.seconds,
          )

          // Navigate to Schedule view
          _ <- clickElement(page, ".BottomNav-tab:has-text('Schedule')")

          // Wait for activity to appear in the schedule (retries until found)
          content <- waitUntil(
            page,
            condition = { content =>
              val hasActivity = content.contains(activityDescription) || content.contains("E2E Test Hike")
              val hasScheduleView = content.contains("LinearScheduleView") ||
                                    content.contains("LinearDay") ||
                                    content.contains("Schedule")
              hasActivity && hasScheduleView
            },
            description = s"activity '$activityDescription' to appear in schedule",
            maxDuration = 10.seconds,
          )
        yield assertTrue(content.nonEmpty)
      }
    },
  ).provide(
    embeddedServerLayer,
    playwrightLayer,
    browserLayer,
    BackendSocketApp.layer,
    TicketRoutesApp.layer,
    co.wtf.openspaces.github.GitHubTokenResolver.testLayer,
    SessionService.layer,
    AuthenticatedTicketService.layer,
    ZLayer.succeed(AdminConfig(Set.empty, "test-channel")),
    // Discussion store (in-memory with sample data for E2E verification)
    InMemoryDiscussionDb.storeLayer(DiscussionState.exampleWithDiscussions),
    // Test layers (in-memory/no-op implementations)
    TestLayers.lightningTalkServiceLayer,
    TestLayers.hackathonProjectServiceLayer,
    TestLayers.activityServiceLayer,
    TestLayers.slackNotifierLayer,
    TestLayers.confirmedActionRepositoryLayer,
    TestLayers.userRepositoryLayer,
    TestLayers.locationServiceLayer,
    TestLayers.discussionRepositoryLayer,
    TestLayers.schedulingServiceLayer,
    RandomActionSpawner.layer(initialActive = false),
    ChaosControl.fromSpawner,
    ZLayer.succeed[co.wtf.openspaces.weather.WeatherService]((_, _) => ZIO.succeed(Nil)),
    co.wtf.openspaces.mcp.ScheduleEvents.layer,
    Client.default,
  ) @@ TestAspect.sequential @@ TestAspect.withLiveClock @@ TestAspect.timeout(2.minutes) @@
    (if skipE2E then TestAspect.ignore else TestAspect.identity)

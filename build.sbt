ThisBuild / scalaVersion     := "3.9.0"
ThisBuild / version          := "0.1.0-SNAPSHOT"
ThisBuild / organization     := "com.billding"
ThisBuild / organizationName := "billding"
ThisBuild / testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")

// Declared per project (not at ThisBuild): %%% only resolves Scala.js artifacts
// inside a project that has the Scala.js plugin enabled. At ThisBuild level it
// picks the JVM jars, which broke the shared module's JS tests.
// Scala.js only: keep ZIO at 2.1.23. From 2.1.24 through 2.1.27, zio-http's browser client
// (used for /ticket and the admin API) gets its fiber interrupted before the request is sent
// ("Interrupted by fibers"), so the first state sync fails and the UI stays in "Reconnecting...".
// The E2E test "user can create activity" catches it. 2.1.24's stream ChannelExecutor rework
// is the likely cause. The server (JVM) uses the current ZIO. Retry newer versions with
// `sbt -DjsZio=<version>` and the E2E suite.
lazy val jsZioVersion = sys.props.getOrElse("jsZio", "2.1.23")
lazy val jsZioPin = dependencyOverrides ++= Seq("zio", "zio-streams", "zio-stacktracer", "zio-internal-macros", "zio-test", "zio-test-sbt").map(a => "dev.zio" %%% a % jsZioVersion)

lazy val commonSettings = Seq(
  // neotype-zio-json 0.7.2 (the latest) is built against zio-json 0.10, while zio-schema-json
  // needs 1.1. The codec API it uses is unchanged between them, and the test suites cover the
  // neotype JSON round trips.
  libraryDependencySchemes ++= Seq("dev.zio" % "zio-json_3" % VersionScheme.Always, "dev.zio" % "zio-json_sjs1_3" % VersionScheme.Always),
  libraryDependencies ++= Seq(
    "dev.zio" %%% "zio-test" % "2.1.27" % Test,
    "dev.zio" %%% "zio-test-sbt" % "2.1.27" % Test,
    "dev.zio" %%% "zio-json" % "1.1.0",
  ),
  // Nobody reads the Scaladoc, and `stage` would otherwise build it on every deploy (~10 s).
  Compile / doc / sources := Seq.empty,
  Compile / packageDoc / publishArtifact := false,
)

enablePlugins(DockerPlugin)


name := "sticky-icky"

import org.scalajs.linker.interface.ModuleSplitStyle

lazy val sharedCode =
  crossProject(JSPlatform, JVMPlatform).in(file("shared_code"))
    .settings(commonSettings)
    .settings(
      name := "shared",
      libraryDependencies ++= Seq(
        "dev.zio" %%% "zio-http" % "3.12.0",
        "dev.zio" %%% "zio-schema"          % "1.9.2",
        "dev.zio" %%% "zio-schema-json"     % "1.9.2",
        "dev.zio" %%% "zio-schema-derivation" % "1.9.2",
        "io.github.kitlangton" %%% "neotype" % "0.7.2",
        "io.github.kitlangton" %%% "neotype-zio-json" % "0.7.2",
        "io.github.kitlangton" %%% "neotype-zio-schema" % "0.7.2",
      ),
    )
    .jsSettings(
      jsZioPin,
      scalaJSLinkerConfig ~= {
        _.withModuleKind(ModuleKind.ESModule)
          .withModuleSplitStyle(
            ModuleSplitStyle.SmallModulesFor(List("livechart")))
      })

lazy val client = (project in file("client"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(sharedCode.js)
  .settings(commonSettings)
  .settings(
    jsZioPin,
    name := "client",
    Compile / fastOptJS / artifactPath := baseDirectory.value.getParentFile / "server" / "src" / "main" / "resources" / "public" / "client-fastopt.js",
    Compile / fullOptJS / artifactPath := baseDirectory.value.getParentFile / "server" / "src" / "main" / "resources" / "public" / "client-fastopt.js",
    // zio-http 3.12.0's JS artifact reuses a local variable name in ZClient (11 "Duplicate local
    // variable name" errors), which only the IR checker rejects. The E2E suite runs against this
    // optimized bundle to confirm it works. Re-enable once zio-http publishes a fixed build.
    Compile / fullOptJS / scalaJSLinkerConfig ~= (_.withSourceMap(false).withCheckIR(false)),
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= {
      _.withModuleKind(ModuleKind.ESModule)
        .withModuleSplitStyle(
          ModuleSplitStyle.SmallModulesFor(List("livechart")))
    },
    libraryDependencies ++= Seq(
      "org.scala-js" %%% "scalajs-dom" % "2.8.1",
      "io.github.kitlangton" %%% "animus" % "0.6.8",
      "com.raquo" %%% "laminar" % "17.2.0",
      "dev.laminext" %%% "websocket" % "0.17.1"
    ),
  )

// The schedule as an MCP Apps view: a small entry point that renders the web app's own
// components (it depends on `client` for them) from state fetched through the MCP host.
// A classic script, not an ES module, so a sandboxed view can load it without CORS.
lazy val agentview = (project in file("agentview"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(client)
  .settings(commonSettings)
  .settings(
    jsZioPin,
    name := "agentview",
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.NoModule)),
    Compile / fastOptJS / artifactPath := baseDirectory.value.getParentFile / "server" / "src" / "main" / "resources" / "public" / "agentview.js",
    Compile / fullOptJS / artifactPath := baseDirectory.value.getParentFile / "server" / "src" / "main" / "resources" / "public" / "agentview.js",
    // Same zio-http IR-checker exception as the client (see there).
    Compile / fullOptJS / scalaJSLinkerConfig ~= (_.withSourceMap(false).withCheckIR(false)),
  )

lazy val serviceworker = (project in file("serviceworker"))
  .enablePlugins(ScalaJSPlugin)
  // .dependsOn(sharedCode.js)
  .settings(
    name := "serviceworker",
    Compile / fastOptJS / artifactPath := baseDirectory.value.getParentFile / "server" / "src" / "main" / "resources" / "public" / "sw.js",
    Compile / fullOptJS / artifactPath := baseDirectory.value.getParentFile / "server" / "src" / "main" / "resources" / "public" / "sw.js",
    Compile / fullOptJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    libraryDependencies ++= Seq(
      "org.scala-js" %%% "scalajs-dom" % "2.8.1",
    ),
  )

lazy val server = (project in file("server"))
  .enablePlugins(JavaAppPackaging, AshScriptPlugin)
  .dependsOn(sharedCode.jvm)
  .settings(commonSettings)
  .settings(
    name := "server",
    dockerExposedPorts ++= Seq(8080, 9000, 9001),
    dockerBaseImage := "eclipse-temurin:21",
    dockerUpdateLatest := true,
    dockerBuildxPlatforms := Seq("linux/arm64/v8", "linux/amd64"),
    dockerUsername := Some("swoogles"),
    Compile / mainClass := Some("co.wtf.openspaces.Backend"),

    // Load env vars from ../.env for forked runs (reStart uses a forked JVM)
    // Automatically starts ngrok tunnel and uses HTTPS URL for APP_BASE_URL (for Slack OAuth)
    // Also starts Caddy for local HTTPS
    reStart / envVars := {
      val log = streams.value.log
      val port = 8080
      val baseEnv = Dotenv.load(baseDirectory.value.getParentFile / ".env", log)

      // Start Caddy for local HTTPS (https://localhost:8443 -> http://localhost:8080)
      Caddy.ensureRunning(baseDirectory.value.getParentFile / "Caddyfile.dev", log)

      Ngrok.ensureTunnel(port, log) match {
        case Some(ngrokUrl) => 
          baseEnv
          // Was causing trouble
          // Ngrok.overrideBaseUrl(baseEnv, ngrokUrl)
        case None =>
          log.warn("ngrok not available - using .env APP_BASE_URL")
          baseEnv
      }
    },

    // Production packaging uses full optimized frontend artifacts
    stage := (stage dependsOn (client / Compile / fullOptJS) dependsOn (serviceworker / Compile / fullOptJS) dependsOn (agentview / Compile / fullOptJS)).value,
    // Development run keeps fast frontend artifacts up to date
    reStart := ((reStart) dependsOn (client / Compile / fastOptJS) dependsOn (serviceworker / Compile / fastOptJS) dependsOn (agentview / Compile / fastOptJS)).evaluated,
    

    libraryDependencies ++= Seq(
      "dev.zio" %% "zio" % "2.1.27",
      "dev.zio" %% "zio-direct" % "1.0.0-RC7",
      "dev.zio" %%% "zio-http-testkit" % "3.12.0",
      "dev.zio" %% "zio-logging" % "2.5.3",
      "com.jamesward" %% "zio-http-mcp" % "0.16.2",
      // Database
      "com.augustnagro" %% "magnum" % "1.3.0",
      "org.postgresql" % "postgresql" % "42.7.4",
      "com.zaxxer" % "HikariCP" % "6.2.1",
      "org.flywaydb" % "flyway-core" % "10.21.0",
      "org.flywaydb" % "flyway-database-postgresql" % "10.21.0",
      // E2E testing with Playwright (use latest for ARM Mac support)
      "com.microsoft.playwright" % "playwright" % "1.49.0" % Test,
    ),
  )

lazy val root = (project in file("."))
  .aggregate(client, server, serviceworker, agentview)
  .settings(
    // Make root's stage task depend on server's stage task.
    stage := (server / stage).value
  )

Global / onChangedBuildSource := ReloadOnSourceChanges

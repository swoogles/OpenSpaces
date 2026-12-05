resolvers += Resolver.mavenLocal

// James Ward's sbt 2 replacement for sbt-revolver (no sbt 2 build of sbt-revolver exists yet).
// Dev server: `sbt ~server/runReload`.
addSbtPlugin("com.jamesward" % "sbt-reload" % "0.0.8")
addSbtPlugin("org.scala-js" % "sbt-scalajs" % "1.23.0")
addSbtPlugin("org.portable-scala" % "sbt-scalajs-crossproject" % "1.4.0")
addSbtPlugin("com.github.sbt" % "sbt-native-packager" % "1.13.0")
// NOTE: sbt-dotenv plugin hacks java.lang.ProcessEnvironment (breaks on JDK 17/21).
// We use a tiny project-local Dotenv loader instead (see project/Dotenv.scala).
// addSbtPlugin("io.github.swoogles" % "sbt-codeartifact" % "0.25.0")

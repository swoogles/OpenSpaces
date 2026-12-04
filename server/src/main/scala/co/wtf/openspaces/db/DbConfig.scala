package co.wtf.openspaces.db

import com.zaxxer.hikari.{HikariConfig, HikariDataSource}
import org.flywaydb.core.Flyway
import zio.*

import javax.sql.DataSource
import scala.util.Try

case class DbConfig(
  jdbcUrl: String,
  user: String,
  password: String
)

object DbConfig:
  /** Parse a provider-style DATABASE_URL into a JDBC config.
    *
    * Accepts `postgres://` or `postgresql://`, an optional port (default 5432) and
    * query parameters, which are kept on the JDBC URL. Neon and Fly, for example,
    * hand out `postgresql://user:pass@host/db?sslmode=require`. Credentials may be
    * percent-encoded.
    */
  def parseDatabaseUrl(url: String): Either[String, DbConfig] =
    def decode(value: String) = java.net.URLDecoder.decode(value, java.nio.charset.StandardCharsets.UTF_8)
    for
      uri <- Try(java.net.URI(url.trim)).toEither.left.map(_ => "not a valid URI")
      _ <- Either.cond(
             Set("postgres", "postgresql").contains(Option(uri.getScheme).getOrElse("")),
             (),
             "scheme must be postgres:// or postgresql://",
           )
      host <- Option(uri.getHost).filter(_.nonEmpty).toRight("missing host")
      database <- Option(uri.getRawPath).map(_.stripPrefix("/")).filter(_.nonEmpty).toRight("missing database name")
      userInfo <- Option(uri.getRawUserInfo).toRight("missing user and password")
      credentials <- userInfo.split(":", 2) match
                       case Array(u, p) => Right((decode(u), decode(p)))
                       case _           => Left("missing password")
    yield
      val (user, password) = credentials
      val port = if uri.getPort == -1 then 5432 else uri.getPort
      val query = Option(uri.getRawQuery).filter(_.nonEmpty).fold("")(q => s"?$q")
      DbConfig(s"jdbc:postgresql://$host:$port/$database$query", user, password)

  def fromEnv: ZIO[Any, Throwable, DbConfig] =
    System.env("DATABASE_URL").flatMap {
      case Some(url) =>
        // Never include the URL itself in the error: it contains the password.
        ZIO.fromEither(parseDatabaseUrl(url))
          .mapError(reason => new Exception(s"Failed to parse DATABASE_URL: $reason"))
      case None =>
        // Local dev with separate env vars
        for
          host     <- System.env("DB_HOST").someOrElse("localhost")
          port     <- System.env("DB_PORT").someOrElse("5432")
          database <- System.env("DB_NAME").someOrElse("sticky_icky")
          user     <- System.env("DB_USER").someOrElse("postgres")
          password <- System.env("DB_PASSWORD").someOrElse("")
        yield DbConfig(
          jdbcUrl = s"jdbc:postgresql://$host:$port/$database",
          user = user,
          password = password
        )
    }

  val layer: ZLayer[Any, Throwable, DbConfig] =
    ZLayer.fromZIO(fromEnv)

object DataSourceLive:
  def make(config: DbConfig): HikariDataSource =
    val hikariConfig = HikariConfig()
    hikariConfig.setJdbcUrl(config.jdbcUrl)
    hikariConfig.setUsername(config.user)
    hikariConfig.setPassword(config.password)
    hikariConfig.setMaximumPoolSize(5)
    // Let the pool drain to zero when the app is idle, with no keepalive pings, so
    // scale-to-zero databases (e.g. Neon, which suspends after 5 idle minutes and
    // bills compute by the hour) can actually suspend.
    hikariConfig.setMinimumIdle(0)
    hikariConfig.setIdleTimeout(120000)
    hikariConfig.setKeepaliveTime(0)
    hikariConfig.setMaxLifetime(1800000)
    // A suspended database takes a moment to wake on the first query.
    hikariConfig.setConnectionTimeout(30000)
    HikariDataSource(hikariConfig)

  /** A migrated DataSource. Migrations run before the DataSource is provided, so every
    * layer that reads the database waits for them. (A separate migration layer that nothing
    * depended on was built in parallel with the services, which crashed on a fresh database.)
    */
  val layer: ZLayer[DbConfig, Throwable, DataSource] =
    ZLayer.scoped:
      for
        config <- ZIO.service[DbConfig]
        ds     <- ZIO.acquireRelease(ZIO.attempt(make(config)))(ds => ZIO.succeed(ds.close()))
        _      <- FlywayMigration.migrate(ds)
        _      <- ZIO.logInfo("Flyway migrations completed")
      yield ds

object FlywayMigration:
  def migrate(dataSource: DataSource): Task[Unit] =
    ZIO.attempt:
      Flyway
        .configure()
        .dataSource(dataSource)
        .locations("classpath:db/migration")
        .load()
        .migrate()
      ()


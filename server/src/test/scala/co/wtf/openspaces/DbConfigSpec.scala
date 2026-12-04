package co.wtf.openspaces

import co.wtf.openspaces.db.DbConfig
import zio.test.*

object DbConfigSpec extends ZIOSpecDefault:
  override def spec =
    suite("DbConfig.parseDatabaseUrl")(
      test("Heroku-style URL with explicit port") {
        assertTrue(
          DbConfig.parseDatabaseUrl("postgres://alice:s3cret@db.example.com:5433/sticky") ==
            Right(DbConfig("jdbc:postgresql://db.example.com:5433/sticky", "alice", "s3cret")),
        )
      },
      test("Neon-style URL: postgresql scheme, no port, sslmode kept") {
        assertTrue(
          DbConfig.parseDatabaseUrl(
            "postgresql://neondb_owner:abc123@ep-cool-name-123456.us-east-2.aws.neon.tech/neondb?sslmode=require",
          ) == Right(
            DbConfig(
              "jdbc:postgresql://ep-cool-name-123456.us-east-2.aws.neon.tech:5432/neondb?sslmode=require",
              "neondb_owner",
              "abc123",
            ),
          ),
        )
      },
      test("percent-encoded credentials are decoded") {
        assertTrue(
          DbConfig.parseDatabaseUrl("postgres://bob:p%40ss%3Aword@localhost/db").map(c => (c.user, c.password)) ==
            Right(("bob", "p@ss:word")),
        )
      },
      test("errors never echo the password") {
        val result = DbConfig.parseDatabaseUrl("mysql://carol:topsecret@host/db")
        assertTrue(result.isLeft, !result.left.exists(_.contains("topsecret")))
      },
      test("missing password is rejected") {
        assertTrue(DbConfig.parseDatabaseUrl("postgres://dave@host/db").isLeft)
      },
    )

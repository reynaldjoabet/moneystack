package moneystack.it

import moneystack.Main
import moneystack.platform.Migrations

import com.augustnagro.magnum.magzio.TransactorZIO
import com.zaxxer.hikari.{HikariConfig, HikariDataSource}
import org.testcontainers.postgresql.PostgreSQLContainer
import org.testcontainers.utility.DockerImageName
import zio.*

import java.security.SecureRandom
import java.sql.DriverManager
import java.util.concurrent.atomic.AtomicLong
import javax.sql.DataSource

/**
 * One Postgres container per test JVM (`Test / fork := true`; Testcontainers removes it when the JVM exits), with the
 * real migrations applied once to a template database. Every test gets its own copy of the template, about 20 ms,
 * so tests run in parallel with the same values and no cleanup, and the copy is dropped when the test ends.
 */
object TestDatabase {

  /** The version production runs, pinned like docker-compose.yml's and the cats testkit's (keep them equal). */
  val image: String = sys.env.getOrElse(
    "MONEYSTACK_TEST_POSTGRES",
    "postgres:19-alpine@sha256:6b82e2d3451fb17269ec8993e3aaad8e02f8d729c8c207a0a3cb83a3e938b6b8"
  )

  private val Template = "moneystack_template"

  /** Docker opens the port to the local network, so the password is not a well-known one. */
  private def randomPassword(): String = {
    val bytes = new Array[Byte](18)
    new SecureRandom().nextBytes(bytes)
    java.util.HexFormat.of.formatHex(bytes)
  }

  /** Started on first use, once per JVM; every spec shares it. */
  private lazy val container: PostgreSQLContainer = {
    val c = new PostgreSQLContainer(DockerImageName.parse(image).asCompatibleSubstituteFor("postgres"))
      .withPassword(randomPassword())
      // Every test opens its own small pool.
      .withCommand("postgres", "-c", "max_connections=300")
    c.start()
    val _ = admin(c)(s => s.execute(s"CREATE DATABASE $Template"))
    val _ = Migrations.run(Migrations.Target(urlOf(c, Template), c.getUsername, Some(c.getPassword)), Main.migrations)
    // A database with an open connection can't be copied; Flyway's are closed, and no one may open another.
    val _ = admin(c)(s => s.execute(s"ALTER DATABASE $Template WITH ALLOW_CONNECTIONS false"))
    c
  }

  private def urlOf(c: PostgreSQLContainer, db: String): String =
    s"jdbc:postgresql://${c.getHost}:${c.getMappedPort(5432)}/$db"

  /** Runs `f` on a connection to the container's own database, outside a transaction (CREATE DATABASE needs that). */
  private def admin[A](c: PostgreSQLContainer)(f: java.sql.Statement => A): A = {
    val conn = DriverManager.getConnection(c.getJdbcUrl, c.getUsername, c.getPassword)
    try {
      val s = conn.createStatement()
      try f(s)
      finally s.close()
    } finally conn.close()
  }

  private val counter = new AtomicLong()

  /** A fresh copy of the migrated template, with a small pool that closes with the test; the copy is then dropped. */
  val dataSource: TaskLayer[DataSource] = ZLayer.scoped {
    for {
      c  <- ZIO.attemptBlocking(container)
      db <- ZIO.succeed(s"test_${ProcessHandle.current.pid}_${counter.incrementAndGet()}")
      _  <- ZIO.acquireRelease(ZIO.attemptBlocking(admin(c)(_.execute(s"CREATE DATABASE $db TEMPLATE $Template"))))(_ =>
        ZIO.attemptBlocking(admin(c)(_.execute(s"DROP DATABASE $db WITH (FORCE)"))).orDie
      )
      ds <- ZIO.fromAutoCloseable(ZIO.attemptBlocking {
        val hc = new HikariConfig()
        hc.setJdbcUrl(urlOf(c, db))
        hc.setUsername(c.getUsername)
        hc.setPassword(c.getPassword)
        hc.setMaximumPoolSize(4)
        hc.setMinimumIdle(0)
        new HikariDataSource(hc)
      })
    } yield ds
  }

  val transactor: TaskLayer[TransactorZIO] = dataSource >>> TransactorZIO.layer
}

import com.typesafe.sbt.packager.docker.Cmd
import Dependencies.Versions

ThisBuild / scalaVersion := "3.9.0"
ThisBuild / organization := "io.moneystack"
ThisBuild / version      := "0.1.0"

// scalafix's RemoveUnused reads the compiler's unused warnings from SemanticDB.
ThisBuild / semanticdbEnabled := true

addCommandAlias("fmt", "scalafixAll; scalafmtSbt; scalafmtAll")
addCommandAlias("fmtCheck", "scalafmtSbtCheck; scalafmtCheckAll")
addCommandAlias("lint", "fmtCheck; scalafixAll --check")
addCommandAlias("integrationTest", "Integration/test")
addCommandAlias("testAll", "test; Integration/test")
addCommandAlias("cov", "coverage; test; Integration/test; coverageAggregate; coverageOff")

lazy val commonSettings = Seq(
  scalacOptions ++= Seq(
    "-encoding",
    "UTF-8",
    "-no-indent",
    "-deprecation",
    "-feature",
    "-unchecked",
    "-Wunused:all",
    "-Wvalue-discard",
    "-Wnonunit-statement",
    "-Xkind-projector",
    "-Xmax-inlines",
    "64"
  ),
  // skunk is built on an older otel4s; keep every otel4s module on one version, as mixing them can fail at runtime.
  dependencyOverrides += "org.typelevel" %% "otel4s-semconv-metrics" % Versions.otel4s,
  // Warnings fail CI (GitHub Actions sets CI=true) but not a local build, so work in progress still compiles.
  scalacOptions ++= (if (sys.env.get("CI").contains("true")) Seq("-Werror") else Nil),
  // sbt 2 writes SemanticDB to a separate `meta/` directory, but sbt-scalafix only reads `classDirectory`.
  Compile / semanticdbTargetRoot := (Compile / classDirectory).value,
  Test / semanticdbTargetRoot    := (Test / classDirectory).value
)

/**
 * Suites in an `it` package need Docker (Testcontainers): `test` skips them and
 * `Integration/test` runs only them, from the same test sources.
 */
lazy val Integration = config("integration").extend(Test)

def isIntegration(suite: String): Boolean = suite.contains(".it.")

lazy val integrationSettings = inConfig(Integration)(Defaults.testTasks) ++ Seq(
  Test / testOptions += Tests.Filter(suite => !isIntegration(suite)),
  // Integration's options start from Test's, so drop Test's unit-only filter rather than add to it.
  Integration / testOptions := (Test / testOptions).value.filterNot(_.isInstanceOf[Tests.Filter]) :+ Tests.Filter(isIntegration)
)

lazy val testDeps = Seq(
  "org.scalameta" %% "munit"             % Versions.munit   % Test,
  "org.typelevel" %% "munit-cats-effect" % Versions.munitCE % Test
)

/**
 * Refined scalar types, the app's domain entities and pure helpers (enum JSON codecs, FX, CSV, the auth JSON), shared
 * by every module and by both apps.
 */
lazy val core = (project in file("modules/core"))
  .settings(
    commonSettings,
    name := "moneystack-core",
    libraryDependencies ++= Seq(
      "io.github.iltotore" %% "iron"          % Versions.iron,
      "io.github.iltotore" %% "iron-circe"    % Versions.iron,
      "io.circe"           %% "circe-core"    % Versions.circe,
      "io.circe"           %% "circe-generic" % Versions.circe,
      "org.scalameta"      %% "munit"         % Versions.munit % Test
    )
  )

/** Flyway, and the app's own migrations; each feature module keeps its scripts next to its code. Used by both apps. */
lazy val migrations = (project in file("modules/migrations"))
  .settings(
    commonSettings,
    name := "moneystack-migrations",
    libraryDependencies ++= Seq(
      "org.flywaydb"   % "flyway-database-postgresql" % Versions.flyway,
      "org.postgresql" % "postgresql"                 % Versions.postgresJdbc
    )
  )

/** Skunk codecs for core types, transactions, and route plumbing shared by the feature modules. */
lazy val platform = (project in file("modules/platform"))
  .dependsOn(core, migrations)
  .settings(
    commonSettings,
    name := "moneystack-platform",
    libraryDependencies ++= Seq(
      "io.github.iltotore" %% "iron-skunk"  % Versions.iron,
      "io.github.iltotore" %% "iron-circe"  % Versions.iron,
      "org.tpolecat"       %% "skunk-core"  % Versions.skunk,
      "org.typelevel"      %% "cats-effect" % Versions.ce,
      "org.http4s"         %% "http4s-dsl"  % Versions.http4s,
      "io.circe"           %% "circe-core"  % Versions.circe,
      // JsonHelper: jsoniter-scala reads and writes JSON text into circe's Json, replacing http4s-circe.
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-circe" % Versions.jsoniter
    )
  )

/** Test-only: Testcontainers Postgres fixture and assertions shared by the modules' integration suites. */
lazy val testkit = (project in file("modules/testkit"))
  .dependsOn(platform)
  .settings(
    commonSettings,
    name            := "moneystack-testkit",
    coverageEnabled := false,
    libraryDependencies ++= Seq(
      "org.tpolecat"      %% "skunk-core"                % Versions.skunk,
      "org.typelevel"     %% "munit-cats-effect"         % Versions.munitCE,
      "org.testcontainers" % "testcontainers-postgresql" % Versions.testcontainers,
      "ch.qos.logback"     % "logback-classic"           % Versions.logback
    )
  )

lazy val featureModule = Seq(
  libraryDependencies ++= Seq(
    "io.circe" %% "circe-generic" % Versions.circe,
    "io.circe" %% "circe-parser"  % Versions.circe % Test
  ) ++ testDeps,
  // Testcontainers' containers are only removed when the JVM exits: forking gives each run its own
  // JVM, so they don't pile up in the long-running sbt server. Integration inherits this from Test.
  Test / fork := true
) ++ integrationSettings

// The root app's entities, JSON and pure rules (valuations, model checks, billing), shared by both apps.
lazy val appCore = (project in file("modules/app-core"))
  .dependsOn(core)
  .settings(
    commonSettings,
    name                                   := "moneystack-app-core",
    libraryDependencies += "org.scalameta" %% "munit" % Versions.munit % Test
  )

/**
 * The ledger's domain, its migrations, the reports, and the request and response shapes with their JSON: everything
 * about accounting that doesn't depend on an effect library, shared by the cats module below and the ZIO app.
 */
lazy val accountingCore = (project in file("modules/accounting-core"))
  .dependsOn(core)
  .settings(
    commonSettings,
    name := "moneystack-accounting-core",
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-core"     % Versions.cats,
      "io.circe"      %% "circe-generic" % Versions.circe,
      "io.circe"      %% "circe-parser"  % Versions.circe,
      "org.scalameta" %% "munit"         % Versions.munit % Test
    )
  )

/** General ledger, sales & purchases, inventory, banking and statements (after bigcapital and Akaunting). */
lazy val accounting = (project in file("modules/accounting"))
  .dependsOn(platform, accountingCore, testkit % Test)
  .configs(Integration)
  .settings(commonSettings, featureModule, name := "moneystack-accounting")

/**
 * Investment tracking's domain, its migrations, and the request and response shapes with their JSON: everything about
 * portfolios that doesn't depend on an effect library, shared by the cats module below and the ZIO app.
 */
lazy val portfolioCore = (project in file("modules/portfolio-core"))
  .dependsOn(core)
  .settings(
    commonSettings,
    name := "moneystack-portfolio-core",
    libraryDependencies ++= Seq(
      "io.circe"      %% "circe-generic" % Versions.circe,
      "org.scalameta" %% "munit"         % Versions.munit % Test
    )
  )

/** Investment tracking, net worth and planning (after Wealthfolio, Picsou and MoneyMatter). */
lazy val portfolio = (project in file("modules/portfolio"))
  .dependsOn(platform, portfolioCore, testkit % Test)
  .configs(Integration)
  .settings(commonSettings, featureModule, name := "moneystack-portfolio")

/**
 * The budget's domain, its migrations, and the request and response shapes with their JSON: everything about budgeting
 * that doesn't depend on an effect library, shared by the cats module below and the ZIO app.
 */
lazy val budgetCore = (project in file("modules/budget-core"))
  .dependsOn(core)
  .settings(
    commonSettings,
    name := "moneystack-budget-core",
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-core"    % Versions.cats,
      "io.circe"      %% "circe-parser" % Versions.circe % Test,
      "org.scalameta" %% "munit"        % Versions.munit % Test
    )
  )

/** Personal budgeting: wallets, transactions, budgets, schedules, goals, rules (after Cashew, Expense Manager and MoneyMatter). */
lazy val budget = (project in file("modules/budget"))
  .dependsOn(platform, budgetCore, testkit % Test)
  .configs(Integration)
  .settings(commonSettings, featureModule, name := "moneystack-budget")

/**
 * `stage` builds a runnable app under `target/.../universal/stage`; `Docker/publishLocal` builds the
 * `moneystack` image from it, running as a non-root user (native-packager's default).
 */
lazy val packagingSettings = Seq(
  Compile / mainClass := Some("moneystack.Main"),
  // Size the heap from the container's memory limit, and let the orchestrator restart us on OOM rather than limp on.
  // 60%, not more: under load the process holds about 215 MiB outside the heap, plus short peaks above that.
  // The image's JVM is fixed at 25, so it can also allow Scala's LazyVals the sun.misc.Unsafe it still calls.
  Universal / javaOptions ++= Seq(
    "-J-XX:MaxRAMPercentage=60",
    "-J-XX:+ExitOnOutOfMemoryError",
    "-J--sun-misc-unsafe-memory-access=allow"
  ),
  // Pinned by digest. Dependabot doesn't read build.sbt: when it bumps docker-compose.yml, look up the current digest
  // too (`docker buildx imagetools inspect eclipse-temurin:25-jre-noble`).
  dockerBaseImage    := "eclipse-temurin:25-jre-noble@sha256:e1f573688f5faf6da5726c0edc3a52bfd8b160f512532ba3aa5a37a79d5c9ffb",
  dockerExposedPorts := Seq(8080),
  // The base image is rebuilt only every few weeks, so apply the distribution's security updates on top of it;
  // otherwise CI's image scan fails on vulnerabilities Ubuntu has already fixed. (`USER root` in the final stage.)
  dockerCommands := {
    val cmds = dockerCommands.value
    val root = cmds.lastIndexWhere(_ == Cmd("USER", "root"))
    cmds.patch(
      root + 1,
      Seq(Cmd("RUN", "apt-get update && apt-get upgrade -y --no-install-recommends && rm -rf /var/lib/apt/lists/*")),
      0
    )
  },
  dockerUpdateLatest   := true,
  Docker / packageName := "moneystack",
  Docker / version     := version.value
)

lazy val root = (project in file("."))
  .dependsOn(core, appCore, accounting, portfolio, budget, testkit % Test)
  // `zio` is built and tested with the rest, but never on this app's classpath: both apps have the same classes.
  .aggregate(core, migrations, platform, testkit, appCore, accountingCore, accounting, portfolioCore, portfolio, budgetCore, budget, zioApp)
  .configs(Integration)
  .enablePlugins(JavaAppPackaging, DockerPlugin)
  .settings(
    commonSettings,
    integrationSettings,
    name := "moneystack",
    // Fork for the same reason as featureModule: Testcontainers cleans up only on JVM exit.
    Test / fork := true,
    packagingSettings,
    libraryDependencies ++= Seq(
      "io.github.iltotore"   %% "iron"                                      % Versions.iron,
      "io.github.iltotore"   %% "iron-skunk"                                % Versions.iron,
      "io.github.iltotore"   %% "iron-circe"                                % Versions.iron,
      "org.tpolecat"         %% "skunk-core"                                % Versions.skunk,
      "org.http4s"           %% "http4s-ember-server"                       % Versions.http4s,
      "org.http4s"           %% "http4s-ember-client"                       % Versions.http4s,
      "org.http4s"           %% "http4s-circe"                              % Versions.http4s   % Test,
      "org.http4s"           %% "http4s-dsl"                                % Versions.http4s,
      "io.circe"             %% "circe-core"                                % Versions.circe,
      "io.circe"             %% "circe-generic"                             % Versions.circe,
      "org.typelevel"        %% "cats-effect"                               % Versions.ce,
      "is.cir"               %% "ciris"                                     % Versions.ciris,
      "org.typelevel"        %% "log4cats-slf4j"                            % Versions.log4cats,
      "ch.qos.logback"        % "logback-classic"                           % Versions.logback,
      ("com.github.t3hnar"   %% "scala-bcrypt"                              % Versions.bcrypt).cross(CrossVersion.for3Use2_13),
      "com.github.jwt-scala" %% "jwt-circe"                                 % Versions.jwt,
      "org.typelevel"        %% "otel4s-oteljava"                           % Versions.otel4s,
      "org.typelevel"        %% "otel4s-instrumentation-metrics"            % Versions.otel4s,
      "org.http4s"           %% "http4s-otel4s-middleware-trace-server"     % Versions.otel4sHttp4s,
      "org.http4s"           %% "http4s-otel4s-middleware-metrics"          % Versions.otel4sHttp4s,
      "io.opentelemetry"      % "opentelemetry-exporter-otlp"               % Versions.otelJava % Runtime,
      "io.opentelemetry"      % "opentelemetry-sdk-extension-autoconfigure" % Versions.otelJava % Runtime,
      // Not called by our code (JsonHelper parses with jsoniter), but jwt-circe needs it. Declared so that it, and the
      // jawn-parser under it, never fall behind our circe version when jwt-circe's does (jawn 1.6.0 has CVEs).
      "io.circe" %% "circe-parser" % Versions.circe
    ) ++ testDeps
  )

/**
 * The same app on ZIO: zio-http, Magnum over HikariCP, ZIO's own config and logging. It shares the domain, the
 * migrations and the JSON with the cats app and has classes of the same names, so an application depends on one of
 * the two, never on both. It has every part of the cats app except OpenTelemetry tracing.
 */
lazy val zioApp = (project in file("modules/zio"))
  .dependsOn(core, migrations, appCore, accountingCore, portfolioCore, budgetCore)
  .configs(Integration)
  .enablePlugins(JavaAppPackaging, DockerPlugin)
  .settings(
    commonSettings,
    integrationSettings,
    name := "moneystack-zio",
    packagingSettings,
    Docker / packageName := "moneystack-zio",
    // Testcontainers removes its containers when the JVM exits: fork, so each run gets its own JVM.
    Test / fork := true,
    libraryDependencies ++= Seq(
      "dev.zio"                               %% "zio"                       % Versions.zio,
      "dev.zio"                               %% "zio-http"                  % Versions.zioHttp,
      "dev.zio"                               %% "zio-logging-slf4j2"        % Versions.zioLogging,
      "com.augustnagro"                       %% "magnum"                    % Versions.magnum,
      "com.augustnagro"                       %% "magnumzio"                 % Versions.magnum,
      "com.augustnagro"                       %% "magnumpg"                  % Versions.magnum,
      "com.zaxxer"                             % "HikariCP"                  % Versions.hikari,
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-circe"      % Versions.jsoniter,
      "io.circe"                              %% "circe-parser"              % Versions.circe,
      "com.github.jwt-scala"                  %% "jwt-circe"                 % Versions.jwt,
      ("com.github.t3hnar"                    %% "scala-bcrypt"              % Versions.bcrypt).cross(CrossVersion.for3Use2_13),
      "ch.qos.logback"                         % "logback-classic"           % Versions.logback,
      "dev.zio"                               %% "zio-test"                  % Versions.zio            % Test,
      "dev.zio"                               %% "zio-test-sbt"              % Versions.zio            % Test,
      "org.testcontainers"                     % "testcontainers-postgresql" % Versions.testcontainers % Test
    )
  )

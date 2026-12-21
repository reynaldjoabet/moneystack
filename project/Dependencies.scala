object Dependencies {

  object Versions {
    val iron   = "3.4.1"
    val skunk  = "2.0.0-RC3"
    val http4s = "0.23.39"
    val circe  = "0.14.17"
    // jsoniter-scala-circe only: it brings jsoniter-scala-core at the same version.
    val jsoniter       = "2.45.0"
    val ce             = "3.7.1"
    val log4cats       = "2.8.0"
    val logback        = "1.6.10"
    val bcrypt         = "4.3.0"
    val munit          = "1.3.7"
    val munitCE        = "2.2.1"
    val testcontainers = "2.0.5"
    val flyway         = "13.15.0"
    val postgresJdbc   = "42.7.15"
    val ciris          = "3.15.2"
    val jwt            = "12.0.1"
    val otel4s         = "1.2.0"
    val otel4sHttp4s   = "0.20.0"
    // The OpenTelemetry Java exporter; at least the SDK otel4s-oteljava is built against (1.68.0).
    val otelJava = "1.68.0"
  }

}

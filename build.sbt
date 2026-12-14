ThisBuild / organization         := "io.paymos"
ThisBuild / organizationName     := "Paymos Labs"
ThisBuild / organizationHomepage := Some(url("https://paymos.io"))
ThisBuild / version              := "1.0.0"
ThisBuild / versionScheme        := Some("semver-spec")
ThisBuild / scalaVersion         := "3.3.4"

lazy val root = (project in file("."))
  .settings(
    name := "paymos-scala",
    description := "Official Scala 3 SDK for the Paymos Merchant API (USDT, USDC, USD1, DAI, and gold-backed XAUT)",
    homepage := Some(url("https://paymos.io/docs/server-sdks")),
    licenses := List("MIT" -> url("https://opensource.org/licenses/MIT")),
    scmInfo := Some(
      ScmInfo(
        url("https://github.com/Paymos-labs/scala-sdk"),
        "scm:git:https://github.com/Paymos-labs/scala-sdk.git",
        Some("scm:git:ssh://git@github.com/Paymos-labs/scala-sdk.git")
      )
    ),
    developers := List(
      Developer(
        id = "paymos-labs",
        name = "Paymos Labs",
        email = "support@paymos.io",
        url = url("https://paymos.io")
      )
    ),
    scalacOptions ++= Seq(
      "-release:17",
      "-deprecation",
      "-feature",
      "-unchecked",
      "-Wunused:all",
      "-Werror"
    ),
    Compile / doc / scalacOptions := Seq(
      "-project",
      "Paymos Scala SDK",
      "-project-version",
      version.value,
      "-release:17"
    ),
    Compile / packageBin / packageOptions += Package.ManifestAttributes(
      "Automatic-Module-Name" -> "io.paymos.sdk"
    ),
    libraryDependencies ++= Seq(
      "org.scalameta" %% "munit" % "1.0.3" % Test
    ),
    publishMavenStyle := true,
    Test / publishArtifact := false,
    pomIncludeRepository := (_ => false),
    publishTo := sys.props.get("paymos.stagingDir").map { dir =>
      Resolver.file("local-staging", file(dir))
    }
  )

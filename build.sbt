// build.sbt adapted from https://github.com/pbassiner/sbt-multi-project-example/blob/master/build.sbt

import scala.util.Properties.envOrElse


name := "similarity"
ThisBuild / organization := "de.dnpm.dip"
ThisBuild / scalaVersion := "2.13.18"
ThisBuild / version      := envOrElse("VERSION","0.1.0-SNAPSHOT")

val ownerRepo  = envOrElse("REPOSITORY","dnpm-dip/similarity").split("/")
ThisBuild / githubOwner      := ownerRepo(0)
ThisBuild / githubRepository := ownerRepo(1)


//-----------------------------------------------------------------------------
// PROJECTS
//-----------------------------------------------------------------------------

lazy val global = project
  .in(file("."))
  .settings(
    settings,
    publish / skip := true
  )
  .aggregate(
    core,
    mtb,
    rd,
    dip,
    toys
  )

lazy val core = project
  .settings(
    name := "similarity-core",
    settings,
    libraryTestSettings,
    libraryDependencies ++= Seq(
      dependencies.scalatest,
      dependencies.play_json
    )
  )

lazy val mtb = project
  .settings(
    name := "similarity-mtb",
    settings,
    libraryTestSettings,
    libraryDependencies ++= Seq(
      dependencies.scalatest,
      dependencies.mtb_model,
      dependencies.mtb_generators % Test,
      dependencies.icd10gm,
      dependencies.icdo3,
      dependencies.icd_catalogs,
      dependencies.atc_impl,
      dependencies.atc_catalogs,
      dependencies.hgnc_geneset
    )
  )
  .dependsOn(
    core % "compile->compile;test->test"
  )

lazy val rd = project
  .settings(
    name := "similarity-rd",
    settings,
    libraryTestSettings,
    libraryDependencies ++= Seq(
      dependencies.scalatest,
      dependencies.rd_model,
      dependencies.rd_generators,
      dependencies.hgnc_geneset,
      dependencies.hp_ontology,
      dependencies.alpha_id,
      dependencies.orphanet,
      dependencies.icd10gm,
      dependencies.icd_catalogs,
      dependencies.atc_impl,
      dependencies.atc_catalogs
    )
  )
  .dependsOn(
    core % "compile->compile;test->test"
  )

lazy val dip = project
  .settings(
    name := "similarity-dip",
    settings,
    Test / fork := true,
    libraryDependencies ++= Seq(
      dependencies.scalatest,
      dependencies.service_base,
      dependencies.scalatest,
      dependencies.mtb_model % Test,
      dependencies.mtb_generators % Test,
      dependencies.icd10gm,
      dependencies.icdo3,
      dependencies.icd_catalogs,
      dependencies.atc_impl,
      dependencies.atc_catalogs,
      dependencies.hgnc_geneset
    )
  )
  .dependsOn(
    core
  )

lazy val toys = project
  .in(file("toys"))
  .settings(
    name := "similarity-toys",
    settings,
    publish / skip := true,
    publishLocal / skip := true,
    Test / fork := true,
    libraryDependencies ++= Seq(
      dependencies.scalatest,
      dependencies.scalatest,
      dependencies.mtb_generators % Test,
      dependencies.icd10gm,
      dependencies.icdo3,
      dependencies.icd_catalogs,
      dependencies.atc_impl,
      dependencies.atc_catalogs,
      dependencies.hgnc_geneset,
      dependencies.rd_generators,
      dependencies.hp_ontology,
      dependencies.alpha_id,
      dependencies.orphanet
    )
  )
  .dependsOn(
    core % "test->test",
    mtb % "test->compile;test->test",
    rd % "test->compile"
  )


//-----------------------------------------------------------------------------
// DEPENDENCIES
//-----------------------------------------------------------------------------

lazy val dependencies =
  new {
    val scalatest      = "org.scalatest"     %% "scalatest"             % "3.2.20" % Test
    val play_json      = "org.playframework" %% "play-json"             % "3.0.6"
    val service_base   = "de.dnpm.dip"       %% "service-base"          % "1.5.7"
    val mtb_model      = "de.dnpm.dip"       %% "mtb-dto-model"         % "1.2.5"
    val mtb_generators = "de.dnpm.dip"       %% "mtb-dto-generators"    % "1.2.4"
    val rd_model       = "de.dnpm.dip"       %% "rd-dto-model"          % "1.2.2"
    val rd_generators  = "de.dnpm.dip"       %% "rd-dto-generators"     % "1.2.2" % Test
    val icd10gm        = "de.dnpm.dip"       %% "icd10gm-impl"          % "1.1.5" % Test
    val icdo3          = "de.dnpm.dip"       %% "icdo3-impl"            % "1.1.5" % Test
    val icd_catalogs   = "de.dnpm.dip"       %% "icd-claml-packaged"    % "1.1.5" % Test
    val atc_impl       = "de.dnpm.dip"       %% "atc-impl"              % "1.1.4" % Test
    val atc_catalogs   = "de.dnpm.dip"       %% "atc-catalogs-packaged" % "1.1.4" % Test
    val hgnc_geneset   = "de.dnpm.dip"       %% "hgnc-gene-set-impl"    % "1.1.4" % Test
    val hp_ontology    = "de.dnpm.dip"       %% "hp-ontology"           % "1.2.2" % Test
    val alpha_id       = "de.dnpm.dip"       %% "alpha-id-se"           % "1.2.2" % Test
    val orphanet       = "de.dnpm.dip"       %% "orphanet-ordo"         % "1.2.2" % Test
  }


//-----------------------------------------------------------------------------
// SETTINGS
//-----------------------------------------------------------------------------

lazy val settings = commonSettings

lazy val libraryTestSettings = Seq(
  Test / fork := true,
  Test / javaOptions += "-Xmx3g"
)


// Compiler options from: https://alexn.org/blog/2020/05/26/scala-fatal-warnings/
lazy val compilerOptions = Seq(
  // Feature options
  "-encoding", "utf-8",
  "-explaintypes",
  "-feature",
  "-language:existentials",
  "-language:experimental.macros",
  "-language:higherKinds",
  "-language:implicitConversions",
  "-language:postfixOps",
  "-Ymacro-annotations",

  // Warnings as errors!
  "-Xfatal-warnings",

  // Linting options
  "-unchecked",
  "-Xcheckinit",
  "-Xlint:adapted-args",
  "-Xlint:constant",
  "-Xlint:delayedinit-select",
  "-Xlint:deprecation",
  "-Xlint:doc-detached",
  "-Xlint:inaccessible",
  "-Xlint:infer-any",
  "-Xlint:missing-interpolator",
  "-Xlint:nullary-unit",
  "-Xlint:option-implicit",
  "-Xlint:package-object-classes",
  "-Xlint:poly-implicit-overload",
  "-Xlint:private-shadow",
  "-Xlint:stars-align",
  "-Xlint:type-parameter-shadow",
  "-Wdead-code",
  "-Wextra-implicit",
  "-Wnumeric-widen",
  "-Wunused:imports",
  "-Wunused:locals",
  "-Wunused:patvars",
  "-Wunused:privates",
  "-Wunused:implicits",
  "-Wvalue-discard",
)


lazy val commonSettings = Seq(
  scalacOptions ++= compilerOptions,
  // Jackson as the api-gateway resolves it; play-json alone pulls 2.14.3, which has known advisories (fixed in 2.18.11).
  dependencyOverrides ++= Seq(
    "com.fasterxml.jackson.core" % "jackson-core"     % "2.22.4",
    "com.fasterxml.jackson.core" % "jackson-databind" % "2.22.4",
  ),
  resolvers ++= Seq(
    "Local Maven Repository" at "file://" + Path.userHome.absolutePath + "/.m2/repository",
    Resolver.githubPackages("dnpm-dip"),
    Resolver.githubPackages("KohlbacherLab"),
    Resolver.sonatypeCentralSnapshots
  )
)


import sbt.*

object Dependencies {
  private val CatsVersion = "2.13.0"
  private val CfgVersion = "0.8.0"
  private val StagesVersion = "0.1.0"
  val SparkVersion = "4.3.0"

  val H8IO: Seq[ModuleID] = Seq(
    "io.h8" %% "stages-lib" % StagesVersion,
    "io.h8" %% "cfg" % CfgVersion,
    "io.h8" %% "reflect" % "0.2.2"
  )

  val StagesCats: Seq[ModuleID] = Seq("io.h8" %% "stages-cats" % StagesVersion)

  val Cats: Seq[ModuleID] = Seq("org.typelevel" %% "cats-core" % CatsVersion)

  // Tests build their configs with Psi rather than mocking cfg's nodes, which also gives tags real locations
  val CfgPsi: Seq[ModuleID] = Seq("io.h8" %% "cfg-psi" % CfgVersion)

  val Spark: Seq[ModuleID] = Seq(
    "org.apache.spark" %% "spark-sql" % SparkVersion
  )

  val TestBundle: Seq[ModuleID] = Seq(
    "org.scalatest" %% "scalatest" % "3.2.20",
    "org.scalamock" %% "scalamock-scalatest" % "7.6.3",
    "org.typelevel" %% "cats-laws" % CatsVersion,
    "org.typelevel" %% "discipline-scalatest" % "2.3.0",
    "org.scalatestplus" %% "scalacheck-1-19" % "3.2.20.0",
    "org.scalacheck" %% "scalacheck" % "1.20.0"
  )
}

import sbt.*
import Keys.*

object ScalaSettings {
  type Sett = Def.Setting[?]

  private val unusedWarnings = Def.setting {
    Seq("-Ywarn-unused:imports")
  }

  def Scala212 = "2.12.21"
  def Scala213 = "2.13.18"
  def Scala3 = sys.props.getOrElse("argonaut_scala_3_version", "3.3.9")

  val scalaVersions = Seq(Scala212, Scala213, Scala3)

  lazy val all: Seq[Sett] = Def.settings(
    scalacOptions ++= {
      if (build.isScala3.value) {
        Seq(
          "-Wconf:msg=compiler performs eta-expansion automatically:error",
          "-Wconf:msg=it should not be used as infix operator:error",
          "-Wconf:msg=Implicit parameters should be provided with a `using` clause:error"
        )
      } else {
        Seq(
          unusedWarnings.value,
          Seq(
            "-Xlint"
          )
        ).flatten
      }
    },
    scalacOptions ++= Seq(
      "-deprecation",
      "-unchecked",
      "-feature",
      "-language:implicitConversions,higherKinds"
    ),
    scalacOptions ++= {
      if (scalaBinaryVersion.value == "2.13") {
        Seq("-Wconf:msg=method are copied from the case class constructor:silent")
      } else {
        Nil
      }
    },
    scalacOptions ++= {
      CrossVersion.partialVersion(scalaVersion.value) match {
        case Some((2, _)) =>
          Seq("-Xsource:3")
        case _ =>
          Nil
      }
    },
    scalacOptions ++= {
      CrossVersion.partialVersion(scalaVersion.value) match {
        case Some((2, 11 | 12)) =>
          Seq("-Xfuture")
        case _ =>
          Nil
      }
    }
  ) ++ Seq(Compile, Test).flatMap(c => (c / console / scalacOptions) --= unusedWarnings.value)
}

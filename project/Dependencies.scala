import sbt._
import sbt.Keys._
import org.portablescala.sbtplatformdeps.PlatformDepsPlugin.autoImport._

object Dependencies {

  object Ver {

    // Externally observable
    val cats                  = "2.13.0"
    val hocon                 = "1.4.4"
    val microlibs             = "4.3.0"
    val scala2                = "2.13.18"
    val scala3                = "3.3.9"

    // Internal
    val betterMonadicFor      = "0.3.1"
    val kindProjector         = "0.13.4"
    val scalaJsJavaTime       = "1.0.0"
    val utest                 = "0.8.9"
  }

  object Dep {
    val cats                 = Def.setting("org.typelevel"                 %%% "cats-core"         % Ver.cats)
    val hocon                = Def.setting("com.typesafe"                    % "config"            % Ver.hocon)
    val microlibsStdlibExt   = Def.setting("com.github.japgolly.microlibs" %%% "stdlib-ext"        % Ver.microlibs)
    val microlibsTestUtil    = Def.setting("com.github.japgolly.microlibs" %%% "test-util"         % Ver.microlibs)
    val microlibsUtils       = Def.setting("com.github.japgolly.microlibs" %%% "utils"             % Ver.microlibs)
    val scalaJsJavaTime      = Def.setting("org.scala-js"                  %%% "scalajs-java-time" % Ver.scalaJsJavaTime cross CrossVersion.for3Use2_13)
    val utest                = Def.setting("com.lihaoyi"                   %%% "utest"             % Ver.utest)

    // Compiler plugins
    val betterMonadicFor = compilerPlugin("com.olegpy"     %% "better-monadic-for" % Ver.betterMonadicFor)
    val kindProjector    = compilerPlugin("org.typelevel"  %% "kind-projector"     % Ver.kindProjector cross CrossVersion.full)
  }
}

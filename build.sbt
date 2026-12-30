ThisBuild / homepage      := Some(url("https://github.com/japgolly/clear-config"))
ThisBuild / licenses      := ("Apache-2.0", url("http://opensource.org/licenses/Apache-2.0")) :: Nil
ThisBuild / organization  := "com.github.japgolly.clearconfig"
ThisBuild / startYear     := Some(2016)
ThisBuild / versionScheme := Some("early-semver")

val root    = ClearConfig.root
val coreJVM = ClearConfig.coreJVM
val coreJS  = ClearConfig.coreJS
val hocon   = ClearConfig.hocon

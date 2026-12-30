package japgolly.clearconfig

import cats.Id
import cats.implicits._
import com.typesafe.config.ConfigFactory
import japgolly.microlibs.stdlib_ext.StdlibExt._
import japgolly.microlibs.testutil.TestUtil._
import sourcecode.Line
import utest._

object HoconTest extends TestSuite {

  private def assertSourceContents(src: ConfigSource[Id])(expect: (String, String)*)(implicit l: Line): Unit = {
    val e = expect.toMap
    val a = src.prepare.getOrThrow().all.mapKeysNow(_.value)
    assertMap(src.name.value, a, e)
  }

  private def assertSourceError(src: ConfigSource[Id], expect: String)(implicit l: Line): Unit = {
    val either = src.prepare
    assert(either.isLeft)
    val a = either.getLeftOrThrow()
    assertContains(a, expect)
  }

  private def layeredSources(
    sysProps: Map[String, String],
    layers: (String, String)*,
  ): ConfigSources[Id] = {
    val props = new java.util.Properties
    sysProps.foreach { case (k, v) => props.setProperty(k, v); () }
    Hocon.resolveLayers[Id](
      systemSource = ConfigSource.manual[Id](ConfigSourceName.system.value, sysProps),
      systemConfig = () => ConfigFactory.parseProperties(props),
      layers       = layers.map { case (name, hocon) => ConfigSourceName(name) -> (() => ConfigFactory.parseString(hocon)) },
    )
  }

  override def tests = Tests {
    "reference" - {
      assertSourceContents(Hocon.resource[Id]("reference.conf", optional = false))(
        "test-example-1.foo" -> "This is a string",
        "test-example-1.nested.bar" -> "123",
        "data-center-generic.cluster-size" -> "6",
        "data-center-east.cluster-size" -> "6",
        "data-center-east.name" -> "east",
        "list" -> "[1, abc]",
        "my.host" -> "localhost",
        "my.url" -> "http://localhost:8080",
      )
    }

    "application" - {
      assertSourceContents(Hocon.resource[Id]("application.conf", optional = false))(
        "foo.bar" -> "9000",
        "uses_env_var" -> "bar",
        "my.host" -> "prod.example.com",
      )
    }

    "resourceLeadingSlash" - {
      "resource" - {
        val src = Hocon.resource[Id]("/application.conf", optional = false)
        assertEq(src.name.value, "application.conf")
        assertSourceContents(src)(
          "foo.bar"      -> "9000",
          "uses_env_var" -> "bar",
          "my.host"      -> "prod.example.com",
        )
      }

      "loadWithConfigResource" - {
        val key  = "config.resource"
        val prev = sys.props.get(key)
        try {
          sys.props(key) = "/application.conf"
          val sources = Hocon.load[Id]()
          assertSeq(sources.highToLowPri.map(_.name.value))(
            ConfigSourceName.system.value,
            "application.conf",
            "reference.conf",
          )
          val fooBar = ConfigDef.need[Int]("foo.bar").run(sources).getOrDie()
          assertEq(fooBar, 9000)
        } finally {
          prev match {
            case Some(v) => sys.props(key) = v
            case None    => sys.props.remove(key); ()
          }
        }
      }
    }

    "resourceMissing" - {
      "optional" - {
        val src = Hocon.resource[Id]("does-not-exist.conf", optional = true)
        assertEq(src.name.value, "does-not-exist.conf")
        assertSourceContents(src)()
      }

      "required" - {
        val src = Hocon.resource[Id]("does-not-exist.conf", optional = false)
        assertEq(src.name.value, "does-not-exist.conf")
        assertSourceError(src, "not found")
      }
    }

    "broken" - {
      assertSourceError(Hocon.resource[Id]("broken.conf", optional = false), "Could not resolve substitution")
    }

    "nullValues" - {
      "singleSource" - {
        val src = Hocon.wrap[Id](
          ConfigSourceName("test.conf"),
          ConfigFactory.parseString(
            """
              |present = "hello"
              |absent = null
              |nested {
              |  a = 1
              |  b = null
              |}
              |substNull = ${absent}
            """.stripMargin
          )
        )
        assertSourceContents(src)(
          "present"  -> "hello",
          "nested.a" -> "1",
        )

        val configDef = (
          ConfigDef.need[String]("present"),
          ConfigDef.get[String]("absent"),
          ConfigDef.getOrUse[String]("nested.b", "fallback"),
          ConfigDef.get[String]("substNull"),
        ).tupled

        val ((present, absent, nestedB, substNull), report) =
          configDef.withReport.run(src).getOrDie()

        assertEq(present, "hello")
        assertEq(absent, None)
        assertEq(nestedB, "fallback")
        assertEq(substNull, None)

        assertMultiline(
          report.full,
          """
            |2 sources (highest to lowest priority):
            |  - test.conf
            |  - Default
            |
            |Used keys (4):
            |+-----------+-----------+----------+
            || Key       | test.conf | Default  |
            |+-----------+-----------+----------+
            || absent    | null      |          |
            || nested.b  | null      | fallback |
            || present   | hello     |          |
            || substNull | null      |          |
            |+-----------+-----------+----------+
            |
            |Unused keys (1):
            |+----------+-----------+
            || Key      | test.conf |
            |+----------+-----------+
            || nested.a | 1         |
            |+----------+-----------+
          """.stripMargin.trim
        )
      }

      "nullOverridesLowerLayer" - {
        val sources = layeredSources(
          sysProps = Map.empty,
          "application.conf" ->
            """
              |cleared = null
              |clearedDefault = null
              |kept = "from-app"
              |refToCleared = ${cleared}
            """.stripMargin,
          "reference.conf" ->
            """
              |cleared = "from-ref"
              |clearedDefault = "from-ref-2"
              |onlyRef = "ref-val"
            """.stripMargin,
        )

        val configDef = (
          ConfigDef.get[String]("cleared"),
          ConfigDef.getOrUse[String]("clearedDefault", "default-val"),
          ConfigDef.need[String]("kept"),
          ConfigDef.need[String]("onlyRef"),
          ConfigDef.get[String]("refToCleared"),
        ).tupled

        val ((clearedOpt, clearedDefault, kept, onlyRef, refToCleared), report) =
          configDef.withReport.run(sources).getOrDie()

        assertEq(clearedOpt, None)
        assertEq(clearedDefault, "default-val")
        assertEq(kept, "from-app")
        assertEq(onlyRef, "ref-val")
        assertEq(refToCleared, None)

        assertMultiline(
          report.full,
          """
            |4 sources (highest to lowest priority):
            |  - System
            |  - application.conf
            |  - reference.conf
            |  - Default
            |
            |Used keys (5):
            |+----------------+------------------+----------------+-------------+
            || Key            | application.conf | reference.conf | Default     |
            |+----------------+------------------+----------------+-------------+
            || cleared        | null             | from-ref       |             |
            || clearedDefault | null             | from-ref-2     | default-val |
            || kept           | from-app         |                |             |
            || onlyRef        |                  | ref-val        |             |
            || refToCleared   | null             |                |             |
            |+----------------+------------------+----------------+-------------+
            |
            |Unused keys (0):
            |No data to report.
          """.stripMargin.trim
        )
      }
    }

    "file" - {
      "existing" - {
        val f   = new java.io.File(getClass.getResource("/application.conf").toURI)
        val src = Hocon.file[Id](f, optional = false)
        assertEq(src.name.value, "application.conf")
        assertSourceContents(src)(
          "foo.bar"      -> "9000",
          "uses_env_var" -> "bar",
          "my.host"      -> "prod.example.com",
        )
      }

      "missingOptional" - {
        val f   = new java.io.File("/tmp/clearconfig-does-not-exist-test.conf")
        val src = Hocon.file[Id](f, optional = true)
        assertEq(src.name.value, "clearconfig-does-not-exist-test.conf")
        assertSourceContents(src)()
      }

      "missingRequired" - {
        val f   = new java.io.File("/tmp/clearconfig-does-not-exist-test.conf")
        val src = Hocon.file[Id](f, optional = false)
        assertEq(src.name.value, "clearconfig-does-not-exist-test.conf")
        assertSourceError(src, "No such file")
      }
    }

    "url" - {
      "existing" - {
        val u   = getClass.getResource("/application.conf")
        val src = Hocon.url[Id](u, optional = false)
        assertEq(src.name.value, "application.conf")
        assertSourceContents(src)(
          "foo.bar"      -> "9000",
          "uses_env_var" -> "bar",
          "my.host"      -> "prod.example.com",
        )
      }

      "missingOptional" - {
        val u   = new java.io.File("/tmp/clearconfig-does-not-exist-test.conf").toURI.toURL
        val src = Hocon.url[Id](u, optional = true)
        assertEq(src.name.value, "clearconfig-does-not-exist-test.conf")
        assertSourceContents(src)()
      }

      "missingRequired" - {
        val u   = new java.io.File("/tmp/clearconfig-does-not-exist-test.conf").toURI.toURL
        val src = Hocon.url[Id](u, optional = false)
        assertEq(src.name.value, "clearconfig-does-not-exist-test.conf")
        assertSourceError(src, "No such file")
      }

      "sourceName" - {
        assertEq(Hocon.sourceName(new java.net.URL("https://example.com/")).value, "example.com")
        assertEq(Hocon.sourceName(new java.net.URL("https://example.com")).value, "example.com")
        assertEq(Hocon.sourceName(new java.net.URL("https://example.com/a/b/prod.conf?token=123")).value, "prod.conf")
        assertEq(Hocon.sourceName(new java.net.URL("file:///a/b/app.conf")).value, "app.conf")
      }
    }

    "invalidUrl" - {
      "url" - {
        val src = Hocon.url[Id]("not a valid url", optional = false)
        assertEq(src.name.value, "not a valid url")
        assertSourceError(src, "no protocol")
      }

      "loadWithConfigUrl" - {
        val key  = "config.url"
        val prev = sys.props.get(key)
        try {
          sys.props(key) = "not a valid url"
          val sources = Hocon.load[Id]()
          val result  = ConfigDef.need[Int]("foo.bar").run(sources)
          result match {
            case ConfigResult.PreparationFailure(name, err) =>
              assertEq(name.value, "not a valid url")
              assertContains(err, "no protocol")
            case other =>
              fail(s"Expected PreparationFailure, got: $other")
          }
        } finally {
          prev match {
            case Some(v) => sys.props(key) = v
            case None    => sys.props.remove(key); ()
          }
        }
      }
    }

    "malformedSyntax" - {
      "defaultAppLayers" - {
        val layers  = Hocon.defaultAppLayers("malformed")
        val sources = Hocon.resolveLayers[Id](
          systemSource = ConfigSource.empty[Id](ConfigSourceName.system.value),
          systemConfig = () => ConfigFactory.empty(),
          layers       = layers,
        )
        val result = ConfigDef.need[Int]("foo.bar").run(sources)
        result match {
          case ConfigResult.PreparationFailure(name, err) =>
            assertEq(name.value, "malformed.conf")
            assertContains(err, "malformed.conf")
          case other =>
            fail(s"Expected PreparationFailure, got: $other")
        }
      }

      "loadWithConfigResource" - {
        val key  = "config.resource"
        val prev = sys.props.get(key)
        try {
          sys.props(key) = "malformed.conf"
          val sources = Hocon.load[Id]()
          val result  = ConfigDef.need[Int]("foo.bar").run(sources)
          result match {
            case ConfigResult.PreparationFailure(name, err) =>
              assertEq(name.value, "malformed.conf")
              assertContains(err, "malformed.conf")
            case other =>
              fail(s"Expected PreparationFailure, got: $other")
          }
        } finally {
          prev match {
            case Some(v) => sys.props(key) = v
            case None    => sys.props.remove(key); ()
          }
        }
      }
    }

    "multipleOverrideProps" - {
      val k1    = "config.resource"
      val k2    = "config.file"
      val prev1 = sys.props.get(k1)
      val prev2 = sys.props.get(k2)
      try {
        sys.props(k1) = "application.conf"
        sys.props(k2) = "/tmp/other.conf"
        val sources = Hocon.load[Id]()
        val result  = ConfigDef.need[Int]("foo.bar").run(sources)
        result match {
          case ConfigResult.PreparationFailure(name, err) =>
            assertEq(name.value, "HOCON")
            assertContains(err, "More than one")
            assertContains(err, "config.resource='application.conf'")
            assertContains(err, "config.file='/tmp/other.conf'")
          case other =>
            fail(s"Expected PreparationFailure, got: $other")
        }
      } finally {
        prev1 match {
          case Some(v) => sys.props(k1) = v
          case None    => sys.props.remove(k1); ()
        }
        prev2 match {
          case Some(v) => sys.props(k2) = v
          case None    => sys.props.remove(k2); ()
        }
      }
    }

    "load" - {
      val sources = Hocon.load[Id]()
      val names = sources.highToLowPri.map(_.name.value)
      assertSeq(names)(ConfigSourceName.system.value, "application.conf", "application.properties", "reference.conf")

      val configDef = (
        ConfigDef.need[Int]("foo.bar"),
        ConfigDef.need[String]("my.host"),
        ConfigDef.need[String]("my.url"),
        ConfigDef.need[Int]("app-prop"),
      ).tupled <* Hocon.loadConfigDef

      val ((fooBar, host, url, appProp), report) = configDef.withReport.run(sources).getOrDie()
      assertEq(fooBar, 9000)
      assertEq(host, "prod.example.com")
      assertEq(url, "http://prod.example.com:8080")
      assertEq(appProp, 123)

      assertMultiline(
        report.mapUnused(_.withoutSources(ConfigSourceName.system)).full,
        """
          |4 sources (highest to lowest priority):
          |  - System
          |  - application.conf
          |  - application.properties
          |  - reference.conf
          |
          |Used keys (7):
          |+-----------------+------------------+------------------------+------------------------------+
          || Key             | application.conf | application.properties | reference.conf               |
          |+-----------------+------------------+------------------------+------------------------------+
          || app-prop        |                  | 123                    |                              |
          || config.file     |                  |                        |                              |
          || config.resource |                  |                        |                              |
          || config.url      |                  |                        |                              |
          || foo.bar         | 9000             |                        |                              |
          || my.host         | prod.example.com |                        | localhost                    |
          || my.url          |                  |                        | http://prod.example.com:8080 |
          |+-----------------+------------------+------------------------+------------------------------+
          |
          |Unused keys (7):
          |+----------------------------------+------------------+------------------+
          || Key                              | application.conf | reference.conf   |
          |+----------------------------------+------------------+------------------+
          || data-center-east.cluster-size    |                  | 6                |
          || data-center-east.name            |                  | east             |
          || data-center-generic.cluster-size |                  | 6                |
          || list                             |                  | [1, abc]         |
          || test-example-1.foo               |                  | This is a string |
          || test-example-1.nested.bar        |                  | 123              |
          || uses_env_var                     | bar              |                  |
          |+----------------------------------+------------------+------------------+
        """.stripMargin.trim
      )
    }

    "crossFileSubstitutions" - {
      "appAndRefAndSystem" - {
        val sources = layeredSources(
          sysProps = Map(
            "env.name" -> "staging",
            "base.dir" -> "/srv/app",
          ),
          "application.conf" ->
            """
              |my.host = "prod.example.com"
              |log.dir = ${base.dir}"/logs/"${env.name}
              |from.ref = ${ref.only}"-extended"
              |items = ${items} ["c", "d"]
              |self.concat = "hello"
              |self.concat = ${self.concat}" world"
              |dc.east = ${dc.generic} { name = "east" }
            """.stripMargin,
          "reference.conf" ->
            """
              |env.name = "dev"
              |base.dir = "/var/app"
              |ref.only = "base"
              |my.host = "localhost"
              |my.url = "http://"${my.host}":8080/"${env.name}
              |items = ["a", "b"]
              |dc.generic = { cluster-size = 6 }
              |unused.key = "ignored"
            """.stripMargin,
        )

        val configDef = (
          ConfigDef.need[String]("my.host"),
          ConfigDef.need[String]("my.url"),
          ConfigDef.need[String]("log.dir"),
          ConfigDef.need[String]("from.ref"),
          ConfigDef.need[List[String]]("items"),
          ConfigDef.need[String]("self.concat"),
          ConfigDef.need[Int]("dc.east.cluster-size"),
          ConfigDef.need[String]("dc.east.name"),
        ).tupled

        val ((host, url, logDir, fromRef, items, selfConcat, clusterSize, dcName), report) =
          configDef.withReport.run(sources).getOrDie()

        assertEq(host, "prod.example.com")
        assertEq(url, "http://prod.example.com:8080/staging")
        assertEq(logDir, "/srv/app/logs/staging")
        assertEq(fromRef, "base-extended")
        assertEq(items, List("a", "b", "c", "d"))
        assertEq(selfConcat, "hello world")
        assertEq(clusterSize, 6)
        assertEq(dcName, "east")

        assertMultiline(
          report.full,
          """
            |3 sources (highest to lowest priority):
            |  - System
            |  - application.conf
            |  - reference.conf
            |
            |Used keys (12):
            |+-------------------------+----------+-----------------------+--------------------------------------+
            || Key                     | System   | application.conf      | reference.conf                       |
            |+-------------------------+----------+-----------------------+--------------------------------------+
            || base.dir                | /srv/app |                       | /var/app                             |
            || dc.east.cluster-size    |          | 6                     |                                      |
            || dc.east.name            |          | east                  |                                      |
            || dc.generic.cluster-size |          |                       | 6                                    |
            || env.name                | staging  |                       | dev                                  |
            || from.ref                |          | base-extended         |                                      |
            || items                   |          | [a, b, c, d]          | [a, b]                               |
            || log.dir                 |          | /srv/app/logs/staging |                                      |
            || my.host                 |          | prod.example.com      | localhost                            |
            || my.url                  |          |                       | http://prod.example.com:8080/staging |
            || ref.only                |          |                       | base                                 |
            || self.concat             |          | hello world           |                                      |
            |+-------------------------+----------+-----------------------+--------------------------------------+
            |
            |Unused keys (1):
            |+------------+----------------+
            || Key        | reference.conf |
            |+------------+----------------+
            || unused.key | ignored        |
            |+------------+----------------+
          """.stripMargin.trim
        )
      }

      "systemOverridesApp" - {
        val sources = layeredSources(
          sysProps = Map(
            "my.host" -> "override.example.com",
            "app.port" -> "9999",
          ),
          "application.conf" ->
            """
              |my.host = "prod.example.com"
              |app.port = 8080
              |app.url = "http://"${my.host}":"${app.port}
            """.stripMargin,
          "reference.conf" ->
            """
              |my.host = "localhost"
              |my.url = "http://"${my.host}":8080"
            """.stripMargin,
        )

        val configDef = (
          ConfigDef.need[String]("my.host"),
          ConfigDef.need[Int]("app.port"),
          ConfigDef.need[String]("app.url"),
          ConfigDef.need[String]("my.url"),
        ).tupled

        val ((host, port, appUrl, refUrl), report) =
          configDef.withReport.run(sources).getOrDie()

        assertEq(host, "override.example.com")
        assertEq(port, 9999)
        assertEq(appUrl, "http://override.example.com:9999")
        assertEq(refUrl, "http://override.example.com:8080")

        assertMultiline(
          report.full,
          """
            |3 sources (highest to lowest priority):
            |  - System
            |  - application.conf
            |  - reference.conf
            |
            |Used keys (4):
            |+----------+----------------------+----------------------------------+----------------------------------+
            || Key      | System               | application.conf                 | reference.conf                   |
            |+----------+----------------------+----------------------------------+----------------------------------+
            || app.port | 9999                 | 8080                             |                                  |
            || app.url  |                      | http://override.example.com:9999 |                                  |
            || my.host  | override.example.com | prod.example.com                 | localhost                        |
            || my.url   |                      |                                  | http://override.example.com:8080 |
            |+----------+----------------------+----------------------------------+----------------------------------+
            |
            |Unused keys (0):
            |No data to report.
          """.stripMargin.trim
        )
      }

      "optionalSubstitutions" - {
        val sources = layeredSources(
          sysProps = Map.empty,
          "application.conf" ->
            """
              |foo = ${?CLEARCONFIG_UNSET_ENV_VAR}
              |bar = ${?foo}
              |baz = ${?FOO}
              |qux = "app-fallback"
              |qux = ${?CLEARCONFIG_UNSET_ENV_VAR}
              |nested {
              |  x = ${?CLEARCONFIG_UNSET_ENV_VAR}
              |  y = 2
              |}
            """.stripMargin,
          "reference.conf" ->
            """
              |foo = "from-ref"
              |baz = "baz-ref"
              |qux = "qux-ref"
              |nested {
              |  x = 1
              |  y = 0
              |}
            """.stripMargin,
        )

        val configDef = (
          ConfigDef.need[String]("foo"),
          ConfigDef.need[String]("bar"),
          ConfigDef.need[String]("baz"),
          ConfigDef.need[String]("qux"),
          ConfigDef.need[Int]("nested.x"),
          ConfigDef.need[Int]("nested.y"),
        ).tupled

        val ((foo, bar, baz, qux, nestedX, nestedY), report) =
          configDef.withReport.run(sources).getOrDie()

        assertEq(foo, "from-ref")
        assertEq(bar, "from-ref")
        assertEq(baz, "bar")
        assertEq(qux, "app-fallback")
        assertEq(nestedX, 1)
        assertEq(nestedY, 2)

        assertMultiline(
          report.full,
          """
            |3 sources (highest to lowest priority):
            |  - System
            |  - application.conf
            |  - reference.conf
            |
            |Used keys (6):
            |+----------+------------------+----------------+
            || Key      | application.conf | reference.conf |
            |+----------+------------------+----------------+
            || bar      | from-ref         |                |
            || baz      | bar              | baz-ref        |
            || foo      |                  | from-ref       |
            || nested.x |                  | 1              |
            || nested.y | 2                | 0              |
            || qux      | app-fallback     | qux-ref        |
            |+----------+------------------+----------------+
            |
            |Unused keys (0):
            |No data to report.
          """.stripMargin.trim
        )
      }

      "unresolvedOnlyFailsBrokenLayer" - {
        val sources = layeredSources(
          sysProps = Map.empty,
          "application.conf" -> "bad = ${does.not.exist}",
          "reference.conf"   -> "good = 42",
        )
        val Seq(_, appSrc, refSrc) = sources.highToLowPri
        assertSourceError(appSrc, "Could not resolve substitution")
        assertSourceContents(refSrc)("good" -> "42")
      }

      "cycleDoesNotThrowEagerly" - {
        val sources = layeredSources(
          sysProps = Map.empty,
          "application.conf" ->
            """
              |a = ${b}
              |b = ${a}
            """.stripMargin,
          "reference.conf" -> "good = 42",
        )
        val Seq(_, appSrc, refSrc) = sources.highToLowPri
        assertSourceError(appSrc, "cycle")
        assertSourceContents(refSrc)("good" -> "42")

        val result = ConfigDef.need[Int]("good").run(sources)
        result match {
          case ConfigResult.PreparationFailure(name, err) =>
            assertEq(name.value, "application.conf")
            assertContains(err, "cycle")
          case other =>
            fail(s"Expected PreparationFailure, got: $other")
        }
      }

      "cycleInLowerLayerDoesNotBlameHigherLayer" - {
        val sources = layeredSources(
          sysProps = Map("my.key" -> "from-sys"),
          "application.conf" -> "my.key = from-app",
          "reference.conf" ->
            """
              |a = ${b}
              |b = ${a}
            """.stripMargin,
        )
        val Seq(_, appSrc, refSrc) = sources.highToLowPri
        assertSourceContents(appSrc)("my.key" -> "from-app")
        assertSourceError(refSrc, "cycle")

        val result = ConfigDef.need[String]("my.key").run(sources)
        result match {
          case ConfigResult.PreparationFailure(name, err) =>
            assertEq(name.value, "reference.conf")
            assertContains(err, "cycle")
          case other =>
            fail(s"Expected PreparationFailure, got: $other")
        }
      }

      "crossLayerTypeConflictDoesNotThrowEagerly" - {
        val sources = layeredSources(
          sysProps = Map.empty,
          "application.conf" -> "a = { x = 1 }",
          "reference.conf" ->
            """
              |a = [1]
              |b = ${a} [2]
            """.stripMargin,
        )
        val result = ConfigDef.need[String]("b").run(sources)
        result match {
          case ConfigResult.PreparationFailure(name, err) =>
            assertEq(name.value, "application.conf")
            assertContains(err, "Cannot concatenate")
          case other =>
            fail(s"Expected PreparationFailure, got: $other")
        }
      }
    }

    "intermediateValues" - {
      "objectSubstitutionPrecisionAndUnused" - {
        val sources = layeredSources(
          sysProps = Map.empty,
          "application.conf" ->
            """
              |overridden = "hardcoded"
              |unused.x = ${unused.y}
            """.stripMargin,
          "reference.conf" ->
            """
              |dc.generic {
              |  cluster-size = 6
              |  rack-count = 2
              |  region = "default"
              |}
              |dc.east = ${dc.generic} {
              |  name = "east"
              |  rack-count = 4
              |}
              |chain.a = "root"
              |chain.b = ${chain.a}"-mid"
              |chain.c = ${chain.b}"-leaf"
              |shadowed.dep = "only-in-ref"
              |overridden = ${shadowed.dep}
              |unused.y = "unused-intermediate"
            """.stripMargin,
        )

        val configDef = (
          ConfigDef.need[Int]("dc.east.cluster-size"),
          ConfigDef.need[String]("dc.east.name"),
          ConfigDef.need[Int]("dc.east.rack-count"),
          ConfigDef.need[String]("chain.c"),
          ConfigDef.need[String]("overridden"),
        ).tupled

        val ((clusterSize, dcName, rackCount, chainC, overridden), report) =
          configDef.withReport.run(sources).getOrDie()

        assertEq(clusterSize, 6)
        assertEq(dcName, "east")
        assertEq(rackCount, 4)
        assertEq(chainC, "root-mid-leaf")
        assertEq(overridden, "hardcoded")

        assertMultiline(
          report.full,
          """
            |3 sources (highest to lowest priority):
            |  - System
            |  - application.conf
            |  - reference.conf
            |
            |Used keys (8):
            |+-------------------------+------------------+----------------+
            || Key                     | application.conf | reference.conf |
            |+-------------------------+------------------+----------------+
            || chain.a                 |                  | root           |
            || chain.b                 |                  | root-mid       |
            || chain.c                 |                  | root-mid-leaf  |
            || dc.east.cluster-size    |                  | 6              |
            || dc.east.name            |                  | east           |
            || dc.east.rack-count      |                  | 4              |
            || dc.generic.cluster-size |                  | 6              |
            || overridden              | hardcoded        | only-in-ref    |
            |+-------------------------+------------------+----------------+
            |
            |Unused keys (6):
            |+-----------------------+---------------------+---------------------+
            || Key                   | application.conf    | reference.conf      |
            |+-----------------------+---------------------+---------------------+
            || dc.east.region        |                     | default             |
            || dc.generic.rack-count |                     | 2                   |
            || dc.generic.region     |                     | default             |
            || shadowed.dep          |                     | only-in-ref         |
            || unused.x              | unused-intermediate |                     |
            || unused.y              |                     | unused-intermediate |
            |+-----------------------+---------------------+---------------------+
          """.stripMargin.trim
        )
      }

      "standaloneResource" - {
        val src = Hocon.resource[Id]("reference.conf", optional = false)
        val (clusterSize, report) =
          ConfigDef.need[Int]("data-center-east.cluster-size").withReport.run(src).getOrDie()

        assertEq(clusterSize, 6)
        assertMultiline(
          report.full,
          """
            |1 source:
            |  - reference.conf
            |
            |Used keys (2):
            |+----------------------------------+----------------+
            || Key                              | reference.conf |
            |+----------------------------------+----------------+
            || data-center-east.cluster-size    | 6              |
            || data-center-generic.cluster-size | 6              |
            |+----------------------------------+----------------+
            |
            |Unused keys (6):
            |+---------------------------+-----------------------+
            || Key                       | reference.conf        |
            |+---------------------------+-----------------------+
            || data-center-east.name     | east                  |
            || list                      | [1, abc]              |
            || my.host                   | localhost             |
            || my.url                    | http://localhost:8080 |
            || test-example-1.foo        | This is a string      |
            || test-example-1.nested.bar | 123                   |
            |+---------------------------+-----------------------+
          """.stripMargin.trim
        )
      }

      "envVarSourcePromotion" - {
        val app = Hocon.resource[Id]("application.conf", optional = false)
        val env = ConfigSource.manual[Id]("Env")("FOO" -> "bar", "UNUSED_ENV" -> "nope")
        val (v, report) =
          ConfigDef.need[String]("uses_env_var").withReport.run(app > env).getOrDie()

        assertEq(v, "bar")
        assertMultiline(
          report.full,
          """
            |2 sources (highest to lowest priority):
            |  - application.conf
            |  - Env
            |
            |Used keys (2):
            |+--------------+------------------+-----+
            || Key          | application.conf | Env |
            |+--------------+------------------+-----+
            || FOO          |                  | bar |
            || uses_env_var | bar              |     |
            |+--------------+------------------+-----+
            |
            |Unused keys (3):
            |+------------+------------------+------+
            || Key        | application.conf | Env  |
            |+------------+------------------+------+
            || UNUSED_ENV |                  | nope |
            || foo.bar    | 9000             |      |
            || my.host    | prod.example.com |      |
            |+------------+------------------+------+
          """.stripMargin.trim
        )
      }
    }

    "demo" - {
      import japgolly.clearconfig._
      import cats.Id
      import cats.implicits._

      val configDef = ConfigDef.need[Int]("foo.bar") <* Hocon.loadConfigDef
      val sources = Hocon.load[Id]()
      val fooBar = configDef.run(sources).getOrDie()
      fooBar
    }
  }
}

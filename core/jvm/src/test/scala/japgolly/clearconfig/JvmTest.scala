package japgolly.clearconfig

import cats.{Eq, Id}
import japgolly.microlibs.testutil.TestUtil._
import java.io.File
import java.net.{InetAddress, URL}
import java.nio.file.{Files, Path, Paths}
import java.util.{Properties, UUID}
import utest._

object JvmTest extends TestSuite {

  override def tests = Tests {

    "propFileOnClasspath" - {

      "notFoundMandatory" - {
        val src = ConfigSource.propFileOnClasspath[Id]("what.props", optional = false)
        val r = ConfigDef.get[String]("x").run(src)
        assertEq(r, ConfigResult.PreparationFailure(src.name, "File not found."))(Eq.fromUniversalEquals, implicitly)
      }

      "notFoundOptional" - {
        val r = ConfigDef.get[String]("x").run(ConfigSource.propFileOnClasspath[Id]("what.props", optional = true))
        assertEq(r, ConfigResult.Success(None))(Eq.fromUniversalEquals, implicitly)
      }

      "found" - {
        val r = ConfigDef.need[String]("from.file.2").run(ConfigSource.propFileOnClasspath[Id]("blah.props", optional = false))
        assertEq(r, ConfigResult.Success("really good"))(Eq.fromUniversalEquals, implicitly)
      }

    }

    "propFileOnFS" - {
      val tmpFile = new File(System.getProperty("java.io.tmpdir"), s"config-test-${UUID.randomUUID()}.props")
      tmpFile.deleteOnExit()

      "found" - {
        val content = "a=172".getBytes
        Files.write(tmpFile.toPath, content)
        val src = ConfigSource.propFile[Id](tmpFile.getAbsolutePath, optional = false)
        val r = ConfigDef.get[Int]("a").run(src)
        assertEq(r, ConfigResult.Success(Option(172)))(Eq.fromUniversalEquals, implicitly)
      }

      "notFoundMandatory" - {
        val src = ConfigSource.propFile[Id](tmpFile.getAbsolutePath, optional = false)
        val r = ConfigDef.get[String]("x").run(src)
        assertEq(r, ConfigResult.PreparationFailure(src.name, "File not found."))(Eq.fromUniversalEquals, implicitly)
      }

      "notFoundOptional" - {
        val src = ConfigSource.propFile[Id](tmpFile.getAbsolutePath, optional = true)
        val r = ConfigDef.get[String]("x").run(src)
        assertEq(r, ConfigResult.Success(None))(Eq.fromUniversalEquals, implicitly)
      }

    }

    "ofJavaProps" - {
      val defaults = new Properties()
      defaults.setProperty("fromDefault", "def")
      defaults.setProperty("overridden", "old")

      val props = new Properties(defaults)
      props.setProperty("overridden", "new")
      props.put("nonStringVal", Integer.valueOf(42))
      props.put(Integer.valueOf(99), "nonStringKey")

      val src = ConfigSource.point[Id]("props", ConfigStore.ofJavaProps[Id](props))
      assertEq(ConfigDef.need[String]("fromDefault").run(src), ConfigResult.Success("def"))(Eq.fromUniversalEquals, implicitly)
      assertEq(ConfigDef.need[String]("overridden").run(src), ConfigResult.Success("new"))(Eq.fromUniversalEquals, implicitly)
      assertEq(ConfigDef.get[String]("nonStringVal").run(src), ConfigResult.Success(None))(Eq.fromUniversalEquals, implicitly)
      assertEq(ConfigDef.get[String]("99").run(src), ConfigResult.Success(None))(Eq.fromUniversalEquals, implicitly)
    }

    "logbackXmlOnClasspath" - {
      val fakeEnv = ConfigSource.manual[Id]("Env")(
        "LOG_LEVEL_SHIPREQ" -> "DEBUG",
      )
      val result = ConfigDef.logbackXmlOnClasspath.withReport.run(fakeEnv)
      val report = result.getOrDie()._2
      val actual = report.full
      val expect = """|2 sources (highest to lowest priority):
                      |  - Env
                      |  - Default
                      |
                      |Used keys (4):
                      |+-------------------+-------+---------+
                      || Key               | Env   | Default |
                      |+-------------------+-------+---------+
                      || LOG_APPENDER      |       | JSON    |
                      || LOG_LEVEL_MAIN    |       | INFO    |
                      || LOG_LEVEL_ROOT    |       | INFO    |
                      || LOG_LEVEL_SHIPREQ | DEBUG |         |
                      |+-------------------+-------+---------+
                      |
                      |Unused keys (0):
                      |No data to report.
                      |""".stripMargin
      assertMultiline(actual.trim, expect.trim)
    }

    "jvmValueParsers" - {
      "url" - {
        assertEq(ConfigValueParser[URL].parse("http://example.com"), Right(new URL("http://example.com")))(Eq.fromUniversalEquals, implicitly)
        assert(ConfigValueParser[URL].parse("not a url").isLeft)
      }

      "file" - {
        assertEq(ConfigValueParser[File].parse("/tmp/foo.txt"), Right(new File("/tmp/foo.txt")))(Eq.fromUniversalEquals, implicitly)
      }

      "path" - {
        assertEq(ConfigValueParser[Path].parse("/tmp/foo.txt"), Right(Paths.get("/tmp/foo.txt")))(Eq.fromUniversalEquals, implicitly)
        assert(ConfigValueParser[Path].parse("bad\u0000path").isLeft)
      }

      "inetAddress" - {
        assertEq(ConfigValueParser[InetAddress].parse("127.0.0.1"), Right(InetAddress.getByName("127.0.0.1")))(Eq.fromUniversalEquals, implicitly)
      }
    }

    "logbackXmlCommentsAndLocalProps" - {
      val xml =
        """|<configuration>
           |  <!--
           |    <logger name="old" level="${COMMENTED_OUT_VAR}" />
           |  -->
           |  <property name="LOG_DIR" value="${BASE_DIR:-/var/log}/app" />
           |  <variable name="FILE_EXT" value="log" />
           |  <file>${LOG_DIR}/app.${FILE_EXT}</file>
           |  <logger name="multi" level="${MULTI_VAR:-a
           |b}" />
           |</configuration>
           |""".stripMargin
      val report = ConfigDef.logbackXmlContent(xml).withReport.run(ConfigSource.empty[Id]("Env")).getOrDie()._2
      assertMultiline(
        report.full,
        """|2 sources (highest to lowest priority):
           |  - Env
           |  - Default
           |
           |Used keys (2):
           |+-----------+----------+
           || Key       | Default  |
           |+-----------+----------+
           || BASE_DIR  | /var/log |
           || MULTI_VAR | a\nb     |
           |+-----------+----------+
           |
           |Unused keys (0):
           |No data to report.
           |""".stripMargin.trim
      )
    }

  }
}

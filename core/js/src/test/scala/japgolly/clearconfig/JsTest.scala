package japgolly.clearconfig

import cats.Id
import cats.instances.all._
import cats.syntax.all._
import japgolly.microlibs.testutil.TestUtil._
import scala.scalajs.js
import utest._

object JsTest extends TestSuite {

  override def tests = Tests {

    "ofJsObject" - {
      val obj = js.Dynamic.literal(
        str   = "hello",
        num   = 42,
        nul   = null,
        undef = js.undefined,
      )
      val s1 = ConfigSource.point[Id]("JS", ConfigStore.ofJsObject[Id](obj))
      val s2 = ConfigSource.manual[Id]("Fallback")(
        "nul"   -> "from-fallback",
        "undef" -> "from-fallback-2",
      )
      val c = (
        ConfigDef.need[String]("str"),
        ConfigDef.need[Int]("num"),
        ConfigDef.get[String]("nul"),
        ConfigDef.need[String]("undef"),
      ).tupled
      val ((str, num, nul, undef), report) = c.withReport.run(s1 > s2).getOrDie()
      assertEq(str, "hello")
      assertEq(num, 42)
      assertEq(nul, None)
      assertEq(undef, "from-fallback-2")
      assertMultiline(
        report.full,
        """|2 sources (highest to lowest priority):
           |  - JS
           |  - Fallback
           |
           |Used keys (4):
           |+-------+-------+-----------------+
           || Key   | JS    | Fallback        |
           |+-------+-------+-----------------+
           || nul   | null  | from-fallback   |
           || num   | 42    |                 |
           || str   | hello |                 |
           || undef |       | from-fallback-2 |
           |+-------+-------+-----------------+
           |
           |Unused keys (0):
           |No data to report.
           |""".stripMargin.trim
      )
    }

  }
}

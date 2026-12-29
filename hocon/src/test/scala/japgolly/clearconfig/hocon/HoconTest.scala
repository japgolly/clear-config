package japgolly.clearconfig.hocon

import cats.Id
import japgolly.clearconfig._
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

  override def tests = Tests {
    "reference" - {
      assertSourceContents(Hocon.resource[Id]("reference.conf"))(
        "test-example-1.foo" -> "This is a string",
        "test-example-1.nested.bar" -> "123",
        "data-center-generic.cluster-size" -> "6",
        "data-center-east.cluster-size" -> "6",
        "data-center-east.name" -> "east",
        "list" -> "[1, abc]",
      )
    }

    "application" - {
      assertSourceContents(Hocon.resource[Id]("application.conf"))(
        "foo.bar" -> "9000",
        "uses_env_var" -> "bar",
      )
    }

    "broken" - {
      assertSourceError(Hocon.resource[Id]("broken.conf"), "Could not resolve substitution")
    }

    "load" - {
      val sources = Hocon.load[Id]()
      val names = sources.highToLowPri.map(_.name.value)
      assertSeq(names)(ConfigSourceName.system.value, "application.conf", "application.properties", "reference.conf")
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

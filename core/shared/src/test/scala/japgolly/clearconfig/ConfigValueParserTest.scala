package japgolly.clearconfig

import cats.Eq
import cats.instances.all._
import japgolly.clearconfig.Helpers._
import japgolly.microlibs.testutil.TestUtil._
import scala.annotation.nowarn
import utest._

object ConfigValueParserTest extends TestSuite {

  val k = Key("k")
  val pp = implicitly[ConfigValuePreprocessor]

  def testOk[A: ConfigValueParser: Eq](origValue: String, expect: A): Unit =
    assertEq(ConfigValueParser[A].parse(pp.run(origValue)), Right(expect))

  @nowarn("cat=unused")
  def testBad[A: ConfigValueParser: Eq](origValue: String, errorFrag: String = ""): Unit =
    ConfigValueParser[A].parse(pp.run(origValue)) match {
      case Left(e) => assertContainsCI(e, errorFrag)
      case Right(a) => fail(s"Error expected containing '$errorFrag', instead it passed with $a.")
    }

  override def tests = Tests {

    "defaults" - {

      "string" - {
        testOk("qWe", "qWe")
      }

      "double" - {
        testOk[Double]("123", 123)
        testOk[Double]("-3", -3.0)
        testOk[Double]("1.2", 1.2)
        testOk[Double]("0.2", 0.2)
        testOk[Double](".2", 0.2)
        testBad[Double]("X")
        testBad[Double]("123X")
        testBad[Double]("X123")
        testBad[Double]("")
      }

      "float" - {
        testOk[Float]("123", 123f)
        testOk[Float]("-3", -3.0f)
        testOk[Float]("1.2", 1.2f)
        testOk[Float]("0.2", 0.2f)
        testOk[Float](".2", 0.2f)
        testBad[Float]("X", "Float expected.")
        testBad[Float]("123X")
        testBad[Float]("")
      }

      "int" - {
        testOk("123", 123)
        testOk("-3", -3)
        testBad[Int]("X")
        testBad[Int]("123X")
        testBad[Int]("X123")
        testBad[Int]("3.4")
        testBad[Int]("")
      }

      "long" - {
        testOk("123", 123L)
        testOk("-3", -3L)
        testBad[Long]("X")
      }

      "bigInt" - {
        testOk("123", BigInt(123))
        testOk("-99999999999999999999999999", BigInt("-99999999999999999999999999"))
        testBad[BigInt]("X", "BigInt expected.")
        testBad[BigInt]("3.4")
        testBad[BigInt]("")
      }

      "bigDecimal" - {
        testOk("123", BigDecimal(123))
        testOk("-3.5", BigDecimal("-3.5"))
        testOk(".25", BigDecimal("0.25"))
        testBad[BigDecimal]("X", "BigDecimal expected.")
        testBad[BigDecimal]("")
      }

      "boolean" - {
        testOk("1", true)
        testOk("true", true)
        testOk("TRUE", true)
        testOk("t", true)
        testOk("T", true)
        testOk("enabled", true)

        testOk("0", false)
        testOk("false", false)
        testOk("False", false)
        testOk("f", false)
        testOk("F", false)
        testOk("disabled", false)

        testBad[Boolean]("what")
        testBad[Boolean]("")
      }

      "finiteDuration" - {
        import scala.concurrent.duration._
        testOk[FiniteDuration]("3 min", 3.minutes)
        testOk[FiniteDuration]("1 sec 500 ms", 1500.millis)
        testBad[FiniteDuration]("500 years")
        testBad[FiniteDuration]("500 years 1 ns", "cannot be expressed")
      }

      "uuid" - {
        val u = java.util.UUID.fromString("123e4567-e89b-12d3-a456-426614174000")
        testOk("123e4567-e89b-12d3-a456-426614174000", u)
        ConfigValueParser[java.util.UUID].parse("not-a-uuid") match {
          case Left(e)  => assert(!e.contains("Exception"))
          case Right(a) => fail(s"Expected error, got $a")
        }
      }

      "list" - {
        testOk("", List.empty[Int])
        testOk("[]", List.empty[Int])
        testOk("[1]", List(1))
        testOk("[1,2]", List(1, 2))
        testOk("[ 1 , 2 ]", List(1, 2))
      }

      "oneOf" - {
        sealed trait X
        case object A extends X
        case object B extends X
        implicit val eq: Eq[X] = Eq.fromUniversalEquals
        implicit val v: ConfigValueParser[X] = ConfigValueParser.oneOf[X]("A" -> A, "B" -> B).preprocessValue(_.toUpperCase)
        testOk[X]("a", A)
        testOk[X]("A", A)
        testOk[X]("b", B)
        testOk[X]("B", B)
        assertEq(v.parse("c").swap.toOption, Some("Legal values are: A, B."))
      }

//      'url {
//        testOk("http://google.com", new URL("http://google.com"))
//        testBad[URL]("x")
//      }

      "whitespace" - {
        testOk(" a b c  ", "a b c")
        testOk("   124  ", 124)
      }

      "comments" - {
        testOk("x # y # z", "x")
        testOk(" # y # z", "")
        testOk("# y # z", "")
        testOk("36 # hehe what?! 1", 36)
        testOk("136 #", 136)
        testOk("blah!@#!@#", "blah!@#!@#")
        testOk("blah!@#!@# ", "blah!@#!@#")
        testOk("blah!@#!@# # a password", "blah!@#!@#")
      }
    }

    "ensure" - {
      "ok" - assertEq(
        ConfigDef.need("in")(ConfigValueParser[Int].ensure(_ < 150, "Must be < 150.")).run(srcs),
        ConfigResult.Success(100))

      "ko" - assertEq(
        ConfigDef.need("in")(ConfigValueParser[Int].ensure(_ > 150, "Must be > 150.")).run(srcs),
        ConfigResult.QueryFailure(Map(Key("in") -> Some((src1.name, Lookup.Error("Must be > 150.", Some("100"))))), Set.empty, srcNames))
    }

  }
}

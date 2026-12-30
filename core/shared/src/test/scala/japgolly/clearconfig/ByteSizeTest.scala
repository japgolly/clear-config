package japgolly.clearconfig

import cats.{Id, Order}
import cats.instances.all._
import japgolly.microlibs.testutil.TestUtil._
import utest._

object ByteSizeTest extends TestSuite {

  private def testOk(input: String, expected: Long): Unit =
    assertEq(input, ByteSize.parse(input), Right(ByteSize(expected)))

  private def testBad(input: String, errorFrag: String): Unit =
    ByteSize.parse(input) match {
      case Left(e)  => assertContainsCI(e, errorFrag)
      case Right(a) => fail(s"Error expected for '$input' containing '$errorFrag', instead got $a.")
    }

  override def tests = Tests {

    "bytes" - {
      testOk("0", 0L)
      testOk("1", 1L)
      testOk("42", 42L)
      testOk("1024", 1024L)
      testOk("+128", 128L)
      testOk("0b", 0L)
      testOk("1B", 1L)
      testOk("1b", 1L)
      testOk("1 byte", 1L)
      testOk("1 BYTE", 1L)
      testOk("12 bytes", 12L)
      testOk("12 Bytes", 12L)
      testOk("12BYTES", 12L)
      testOk("1.0 B", 1L)
      testOk("9223372036854775807", Long.MaxValue)
      testOk("9223372036854775807 B", Long.MaxValue)
    }

    "decimal (SI)" - {
      testOk("1k", 1_000L)
      testOk("1K", 1_000L)
      testOk("1kb", 1_000L)
      testOk("1kB", 1_000L)
      testOk("1KB", 1_000L)
      testOk("1 kilobyte", 1_000L)
      testOk("2 kilobytes", 2_000L)
      testOk("2 KiloBytes", 2_000L)

      testOk("128M", 128_000_000L)
      testOk("128m", 128_000_000L)
      testOk("128MB", 128_000_000L)
      testOk("128mb", 128_000_000L)
      testOk("128Mb", 128_000_000L)
      testOk("128mB", 128_000_000L)
      testOk("128 megabytes", 128_000_000L)
      testOk("1 megabyte", 1_000_000L)

      testOk("3G", 3_000_000_000L)
      testOk("3g", 3_000_000_000L)
      testOk("3GB", 3_000_000_000L)
      testOk("3 gigabytes", 3_000_000_000L)

      testOk("4T", 4_000_000_000_000L)
      testOk("4tb", 4_000_000_000_000L)
      testOk("4 terabytes", 4_000_000_000_000L)

      testOk("5P", 5_000_000_000_000_000L)
      testOk("5PB", 5_000_000_000_000_000L)
      testOk("5 petabytes", 5_000_000_000_000_000L)

      testOk("9E", 9_000_000_000_000_000_000L)
      testOk("9e", 9_000_000_000_000_000_000L)
      testOk("9EB", 9_000_000_000_000_000_000L)
      testOk("9 exabytes", 9_000_000_000_000_000_000L)

      testOk("0 ZB", 0L)
      testOk("0.001 ZB", 1_000_000_000_000_000_000L)
      testOk("0 YB", 0L)
      testOk("0.000001 YB", 1_000_000_000_000_000_000L)
    }

    "binary (IEC)" - {
      testOk("1Ki", 1_024L)
      testOk("1ki", 1_024L)
      testOk("1KI", 1_024L)
      testOk("1KiB", 1_024L)
      testOk("1kib", 1_024L)
      testOk("1KIB", 1_024L)
      testOk("1 kibibyte", 1_024L)
      testOk("2 kibibytes", 2_048L)

      testOk("64 MiB", 64L * 1024L * 1024L)
      testOk("64 mib", 64L * 1024L * 1024L)
      testOk("64 MIB", 64L * 1024L * 1024L)
      testOk("64MiB", 64L * 1024L * 1024L)
      testOk("64Mi", 64L * 1024L * 1024L)
      testOk("64mi", 64L * 1024L * 1024L)
      testOk("64 mebibytes", 64L * 1024L * 1024L)
      testOk("1 mebibyte", 1024L * 1024L)

      testOk("2 GiB", 2L * 1024L * 1024L * 1024L)
      testOk("2gi", 2L * 1024L * 1024L * 1024L)
      testOk("2 gibibytes", 2L * 1024L * 1024L * 1024L)

      testOk("3 TiB", 3L * 1024L * 1024L * 1024L * 1024L)
      testOk("3ti", 3L * 1024L * 1024L * 1024L * 1024L)
      testOk("3 tebibytes", 3L * 1024L * 1024L * 1024L * 1024L)

      testOk("4 PiB", 4L * 1024L * 1024L * 1024L * 1024L * 1024L)
      testOk("4pi", 4L * 1024L * 1024L * 1024L * 1024L * 1024L)
      testOk("4 pebibytes", 4L * 1024L * 1024L * 1024L * 1024L * 1024L)

      testOk("7 EiB", 7L * 1024L * 1024L * 1024L * 1024L * 1024L * 1024L)
      testOk("7ei", 7L * 1024L * 1024L * 1024L * 1024L * 1024L * 1024L)
      testOk("7 exbibytes", 7L * 1024L * 1024L * 1024L * 1024L * 1024L * 1024L)

      testOk("0 ZiB", 0L)
      testOk("0 YiB", 0L)
    }

    "whitespace" - {
      testOk("  128M  ", 128_000_000L)
      testOk("128 M", 128_000_000L)
      testOk("128   M", 128_000_000L)
      testOk("\t64\tMiB\n", 64L * 1024L * 1024L)
    }

    "decimals" - {
      testOk("1.5 KB", 1_500L)
      testOk("1.15 KB", 1_150L)
      testOk(".5 KB", 500L)
      testOk("0.5 KiB", 512L)
      testOk(".5 KiB", 512L)
      testOk("1.5 MiB", 1_572_864L)
      testOk("0.25 GiB", 268_435_456L)
      testOk("1.1 GiB", 1_181_116_006L)
      testOk("0.2 KiB", 205L)
      testOk("+1.5 MB", 1_500_000L)
    }

    "invalid" - {
      testBad(null, "invalid")
      testBad("", "invalid")
      testBad("   ", "invalid")
      testBad("M", "invalid")
      testBad("MiB", "invalid")
      testBad(".", "invalid")
      testBad("1.", "invalid")
      testBad("1.2.3M", "invalid")
      testBad("128 M B", "invalid")
      testBad("128M 64K", "invalid")
      testBad("128MB!", "invalid")
      testBad("1_000", "invalid")
      testBad("1,000", "invalid")
      testBad("abc", "invalid")

      testBad("-1", "negative")
      testBad("-0", "negative")
      testBad("-128M", "negative")
      testBad("-64 MiB", "negative")

      testBad("1.5", "whole")
      testBad(".5", "whole")
      testBad("1.5 B", "whole")
      testBad("1.5 bytes", "whole")

      testBad("128 foo", "unknown")
      testBad("128X", "unknown")
      testBad("128 MbB", "unknown")
      testBad("128 KiBB", "unknown")

      testBad("9223372036854775808", "overflow")
      testBad("10E", "overflow")
      testBad("8 EiB", "overflow")
      testBad("1 ZB", "overflow")
      testBad("1 ZiB", "overflow")
      testBad("1 YB", "overflow")
      testBad("1 YiB", "overflow")
    }

    "helpers" - {
      assertEq(ByteSize.Zero, ByteSize(0L))
      assertEq(ByteSize.kb(2), ByteSize(2_000L))
      assertEq(ByteSize.mb(3), ByteSize(3_000_000L))
      assertEq(ByteSize.gb(4), ByteSize(4_000_000_000L))
      assertEq(ByteSize.tb(5), ByteSize(5_000_000_000_000L))
      assertEq(ByteSize.pb(6), ByteSize(6_000_000_000_000_000L))
      assertEq(ByteSize.eb(7), ByteSize(7_000_000_000_000_000_000L))
      assertEq(ByteSize.kib(2), ByteSize(2_048L))
      assertEq(ByteSize.mib(3), ByteSize(3L * 1024L * 1024L))
      assertEq(ByteSize.gib(4), ByteSize(4L * 1024L * 1024L * 1024L))
      assertEq(ByteSize.tib(5), ByteSize(5L * 1024L * 1024L * 1024L * 1024L))
      assertEq(ByteSize.pib(6), ByteSize(6L * 1024L * 1024L * 1024L * 1024L * 1024L))
      assertEq(ByteSize.eib(7), ByteSize(7L * 1024L * 1024L * 1024L * 1024L * 1024L * 1024L))
    }

    "typeclasses" - {
      assert(Ordering[ByteSize].lt(ByteSize.kb(1), ByteSize.kib(1)))
      assert(Order[ByteSize].lt(ByteSize.kb(1), ByteSize.kib(1)))

      val cfg = ConfigDef.need[ByteSize]("limit").ensure_>=(ByteSize.kib(1)).ensure_<=(ByteSize.mb(10))
      val ok  = ConfigSource.manual[Id]("S")("limit" -> "5 MB")
      val low = ConfigSource.manual[Id]("S")("limit" -> "500 B")
      assertEq(cfg.run(ok).toEither, Right(ByteSize.mb(5)))
      assert(cfg.run(low).toEither.isLeft)
    }

  }
}

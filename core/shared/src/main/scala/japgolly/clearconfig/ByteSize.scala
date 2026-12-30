package japgolly.clearconfig

import cats.Order
import japgolly.clearconfig.internals.ValueParser
import java.math.MathContext
import java.util.regex.Pattern

final case class ByteSize(bytes: Long)

object ByteSize {

  val Zero: ByteSize = ByteSize(0L)

  def kb(n: Long) : ByteSize = ByteSize(Math.multiplyExact(n, 1_000L))
  def mb(n: Long) : ByteSize = ByteSize(Math.multiplyExact(n, 1_000_000L))
  def gb(n: Long) : ByteSize = ByteSize(Math.multiplyExact(n, 1_000_000_000L))
  def tb(n: Long) : ByteSize = ByteSize(Math.multiplyExact(n, 1_000_000_000_000L))
  def pb(n: Long) : ByteSize = ByteSize(Math.multiplyExact(n, 1_000_000_000_000_000L))
  def eb(n: Long) : ByteSize = ByteSize(Math.multiplyExact(n, 1_000_000_000_000_000_000L))

  def kib(n: Long): ByteSize = ByteSize(Math.multiplyExact(n, 1024L))
  def mib(n: Long): ByteSize = ByteSize(Math.multiplyExact(n, 1024L * 1024L))
  def gib(n: Long): ByteSize = ByteSize(Math.multiplyExact(n, 1024L * 1024L * 1024L))
  def tib(n: Long): ByteSize = ByteSize(Math.multiplyExact(n, 1024L * 1024L * 1024L * 1024L))
  def pib(n: Long): ByteSize = ByteSize(Math.multiplyExact(n, 1024L * 1024L * 1024L * 1024L * 1024L))
  def eib(n: Long): ByteSize = ByteSize(Math.multiplyExact(n, 1024L * 1024L * 1024L * 1024L * 1024L * 1024L))

  private val BigInt0       = BigInt(0)
  private val BigInt1       = BigInt(1)
  private val BigIntMaxLong = BigInt(Long.MaxValue)

  private val ParseRegex =
    Pattern.compile("""^([+-]?(?:\d+(?:\.\d+)?|\.\d+))\s*([a-zA-Z]*)$""")

  private val Units: Map[String, BigInt] = {
    var m = Map.empty[String, BigInt]

    def add(multiplier: BigInt, names: String*): Unit =
      names.foreach(n => m = m.updated(n, multiplier))

    add(BigInt1, "", "b", "byte", "bytes")

    val si = Array("kilo", "mega", "giga", "tera", "peta", "exa", "zetta", "yotta")
    var i = 0
    var dec = BigInt1
    while (i < si.length) {
      dec *= 1000
      val name = si(i)
      val c = name.substring(0, 1)
      add(dec, c, c + "b", name + "byte", name + "bytes")
      i += 1
    }

    val iec = Array("kibi", "mebi", "gibi", "tebi", "pebi", "exbi", "zebi", "yobi")
    i = 0
    var bin = BigInt1
    while (i < iec.length) {
      bin *= 1024
      val name = iec(i)
      val c = name.substring(0, 1)
      add(bin, c + "i", c + "ib", name + "byte", name + "bytes")
      i += 1
    }

    m
  }

  def parse(str: String): Either[String, ByteSize] = {
    if (str == null)
      return Left("Invalid byte size: null")

    val trimmed = str.trim
    val m = ParseRegex.matcher(trimmed)
    if (!m.matches())
      Left(s"Invalid byte size: '$str'")
    else {
      val rawNumStr = m.group(1)
      val unitStr   = m.group(2)
      if (rawNumStr.startsWith("-"))
        Left(s"Byte size cannot be negative: '$str'")
      else {
        val numStr = if (rawNumStr.startsWith("+")) rawNumStr.substring(1) else rawNumStr
        Units.get(unitStr.toLowerCase) match {
          case None =>
            Left(s"Unknown byte size unit: '$unitStr'")
          case Some(multiplier) =>
            val bytesResult: Either[String, BigInt] =
              if (numStr.indexOf('.') >= 0) {
                val bd = BigDecimal(numStr, MathContext.UNLIMITED) * BigDecimal(multiplier, MathContext.UNLIMITED)
                if (multiplier == BigInt1 && !bd.isWhole)
                  Left(s"Byte size must be a whole number of bytes: '$str'")
                else
                  Right(bd.setScale(0, BigDecimal.RoundingMode.HALF_UP).toBigInt)
              } else
                Right(BigInt(numStr) * multiplier)

            bytesResult.flatMap { bytes =>
              if (bytes < BigInt0)
                Left(s"Byte size cannot be negative: '$str'")
              else if (bytes > BigIntMaxLong)
                Left(s"Byte size overflow: '$str' exceeds maximum of ${Long.MaxValue} bytes.")
              else
                Right(ByteSize(bytes.toLong))
            }
        }
      }
    }
  }

  implicit lazy val ordering: Ordering[ByteSize] =
    Ordering.by(_.bytes)

  implicit lazy val catsOrder: Order[ByteSize] =
    Order.from((a, b) => java.lang.Long.compare(a.bytes, b.bytes))

  implicit def valueParser: ValueParser[ByteSize] =
    ValueParser(parse(_))
}

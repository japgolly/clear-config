package japgolly.clearconfig

import cats.Order
import japgolly.clearconfig.internals.ValueParser
import java.math.{BigDecimal => JBigDecimal, MathContext, RoundingMode => JRoundingMode}
import java.util.regex.Pattern

final case class ByteSize(bytes: Long) {

  override def toString =
    s"ByteSize(${bytes}L)"

  /** Formats in human-readable form (e.g. `"128 MB"`, `"64 MiB"`, `"1.5 KB"`),
    * preferring an exact SI or IEC representation when possible, otherwise SI.
    */
  def asStr: String =
    asStr(2)

  def asStr(maxDecimals: Int): String =
    ByteSize.formatAuto(bytes, maxDecimals)

  /** Formats using decimal (SI) units (`B`, `KB`, `MB`, `GB`, `TB`, `PB`, `EB`). */
  def asStrSI: String =
    asStrSI(2)

  def asStrSI(maxDecimals: Int): String =
    ByteSize.formatWith(bytes, ByteSize.SiUnits, 1000L, maxDecimals)

  /** Formats using binary (IEC) units (`B`, `KiB`, `MiB`, `GiB`, `TiB`, `PiB`, `EiB`). */
  def asStrIEC: String =
    asStrIEC(2)

  def asStrIEC(maxDecimals: Int): String =
    ByteSize.formatWith(bytes, ByteSize.IecUnits, 1024L, maxDecimals)
}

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

  private val SiUnits: Array[(Long, String)] = Array(
    1L                         -> "B",
    1_000L                     -> "KB",
    1_000_000L                 -> "MB",
    1_000_000_000L             -> "GB",
    1_000_000_000_000L         -> "TB",
    1_000_000_000_000_000L     -> "PB",
    1_000_000_000_000_000_000L -> "EB",
  )

  private val IecUnits: Array[(Long, String)] = Array(
    1L                                            -> "B",
    1024L                                         -> "KiB",
    1024L * 1024L                                 -> "MiB",
    1024L * 1024L * 1024L                         -> "GiB",
    1024L * 1024L * 1024L * 1024L                 -> "TiB",
    1024L * 1024L * 1024L * 1024L * 1024L         -> "PiB",
    1024L * 1024L * 1024L * 1024L * 1024L * 1024L -> "EiB",
  )

  private def formatDecimal(bd: JBigDecimal): String = {
    val stripped = bd.stripTrailingZeros()
    if (stripped.compareTo(JBigDecimal.ZERO) == 0) "0" else stripped.toPlainString
  }

  private def unitIndex(abs: BigInt, units: Array[(Long, String)]): Int = {
    var idx = units.length - 1
    while (idx > 0 && abs < BigInt(units(idx)._1))
      idx -= 1
    idx
  }

  private def formatWith(bytes: Long, units: Array[(Long, String)], base: Long, maxDecimals: Int): String = {
    val decimals = math.max(0, maxDecimals)
    val sign     = if (bytes < 0) "-" else ""
    val abs      = BigInt(bytes).abs
    if (abs < base)
      s"$sign$abs B"
    else {
      var idx    = unitIndex(abs, units)
      val absDec = new JBigDecimal(abs.bigInteger)
      var scaled = absDec.divide(JBigDecimal.valueOf(units(idx)._1), decimals, JRoundingMode.HALF_UP)
      if (idx + 1 < units.length && scaled.compareTo(JBigDecimal.valueOf(base)) >= 0) {
        idx += 1
        scaled = absDec.divide(JBigDecimal.valueOf(units(idx)._1), decimals, JRoundingMode.HALF_UP)
      }
      s"$sign${formatDecimal(scaled)} ${units(idx)._2}"
    }
  }

  private def tryExact(abs: BigInt, sign: String, units: Array[(Long, String)], maxDecimals: Int): Option[(Int, String)] = {
    val idx = unitIndex(abs, units)
    if (idx == 0)
      None
    else {
      val exact = new JBigDecimal(abs.bigInteger).divide(JBigDecimal.valueOf(units(idx)._1)).stripTrailingZeros()
      val scale = math.max(0, exact.scale)
      if (scale <= maxDecimals)
        Some((scale, s"$sign${exact.toPlainString} ${units(idx)._2}"))
      else
        None
    }
  }

  private def formatAuto(bytes: Long, maxDecimals: Int): String = {
    val decimals = math.max(0, maxDecimals)
    val sign     = if (bytes < 0) "-" else ""
    val abs      = BigInt(bytes).abs
    if (abs < 1000L)
      s"$sign$abs B"
    else
      (tryExact(abs, sign, SiUnits, decimals), tryExact(abs, sign, IecUnits, decimals)) match {
        case (Some((s1, str1)), Some((s2, str2))) => if (s2 < s1) str2 else str1
        case (Some((_, str1)), None)              => str1
        case (None, Some((_, str2)))              => str2
        case (None, None)                         => formatWith(bytes, SiUnits, 1000L, decimals)
      }
  }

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

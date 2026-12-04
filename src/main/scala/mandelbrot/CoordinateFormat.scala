package mandelbrot

import java.math.{MathContext, RoundingMode}
import java.util.Locale
import scala.util.Try

object CoordinateFormat:
  def padded(value: Double): String = padded(BigDecimal.decimal(value))

  /** Twelve characters, retaining trailing zeros and falling back to scientific notation. */
  def padded(value: BigDecimal): String =
    def candidates(style: String): Iterator[String] =
      (15 to 0 by -1).iterator.map { decimals =>
        String.format(Locale.ROOT, s"%.$decimals$style", value.bigDecimal)
      }.filter(_.length == 12)
    val magnitude = value.abs
    val ordinary = if value == 0 || (magnitude >= BigDecimal("0.0001") && magnitude < BigDecimal("1e9")) then candidates("f") else Iterator.empty
    (ordinary ++ candidates("e")).nextOption().getOrElse(String.format(Locale.ROOT, "%.0e", value.bigDecimal))

  def format(value: Double, fits: String => Boolean): String = format(BigDecimal.decimal(value), fits)

  /** Display rounding never changes stored coordinates. */
  def format(value: BigDecimal, fits: String => Boolean): String =
    val rounded = (16 to 1 by -1).iterator.flatMap { digits =>
      val decimal = value.bigDecimal.round(new MathContext(digits, RoundingMode.HALF_UP)).stripTrailingZeros()
      val ordinary = if math.abs(decimal.scale.toLong) <= 1000 then Iterator(decimal.toPlainString) else Iterator.empty
      ordinary ++ Iterator(String.format(Locale.ROOT, s"%.${digits - 1}e", value.bigDecimal))
    }
    (Iterator(value.toString) ++ rounded).find(fits).getOrElse(String.format(Locale.ROOT, "%.0e", value.bigDecimal))

  def parse(text: String, displayed: String, original: Double): Option[Double] =
    if text.trim == displayed then Some(original) else text.trim.toDoubleOption

  def parse(text: String, displayed: String, original: BigDecimal): Option[BigDecimal] =
    if text.trim == displayed then Some(original) else Try(DecimalMath.parse(text.trim)).toOption

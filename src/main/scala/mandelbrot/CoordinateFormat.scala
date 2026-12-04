package mandelbrot

import java.math.{BigDecimal as Decimal, MathContext, RoundingMode}
import java.util.Locale

object CoordinateFormat:
  /** Twelve characters, retaining trailing zeros and falling back to scientific notation. */
  def padded(value: Double): String =
    require(value.isFinite, "Coordinate must be finite")
    def candidates(style: String): Iterator[String] =
      (15 to 0 by -1).iterator.map { decimals =>
        String.format(Locale.ROOT, s"%.$decimals$style", Double.box(value))
      }.filter(_.length == 12)
    val magnitude = math.abs(value)
    val ordinary = if value == 0 || (magnitude >= 0.0001 && magnitude < 1e9) then candidates("f") else Iterator.empty
    (ordinary ++ candidates("e")).next()

  /** Prefer ordinary decimals, reducing displayed precision only as needed. */
  def format(value: Double, fits: String => Boolean): String =
    val rounded = (16 to 1 by -1).iterator.flatMap { digits =>
      val decimal = Decimal.valueOf(value).round(new MathContext(digits, RoundingMode.HALF_UP)).stripTrailingZeros()
      Iterator(decimal.toPlainString, String.format(Locale.ROOT, s"%.${digits - 1}e", Double.box(value)))
    }
    (Iterator(value.toString) ++ rounded).find(fits).getOrElse(String.format(Locale.ROOT, "%.0e", Double.box(value)))

  /** An unchanged rounded display must not overwrite the actual coordinate. */
  def parse(text: String, displayed: String, original: Double): Option[Double] =
    if text.trim == displayed then Some(original) else text.trim.toDoubleOption

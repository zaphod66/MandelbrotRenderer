package mandelbrot

import java.math.{MathContext, RoundingMode}

/** Arithmetic required by coordinate sampling and the fractal recurrence. */
trait Real[A]:
  def fromInt(value: Int): A
  def fromDecimal(value: BigDecimal): A
  def add(a: A, b: A): A
  def subtract(a: A, b: A): A
  def multiply(a: A, b: A): A
  def divide(a: A, b: A): A
  def compare(a: A, b: A): Int

object Real:
  given double: Real[Double] with
    def fromInt(value: Int): Double = value.toDouble
    def fromDecimal(value: BigDecimal): Double = value.toDouble
    def add(a: Double, b: Double): Double = a + b
    def subtract(a: Double, b: Double): Double = a - b
    def multiply(a: Double, b: Double): Double = a * b
    def divide(a: Double, b: Double): Double = a / b
    def compare(a: Double, b: Double): Int = java.lang.Double.compare(a, b)

  def decimal(digits: Int): Real[BigDecimal] = new Real[BigDecimal]:
    private val context = new MathContext(digits, RoundingMode.HALF_EVEN)
    private def wrap(value: java.math.BigDecimal): BigDecimal = new BigDecimal(value, context)
    def fromInt(value: Int): BigDecimal = wrap(java.math.BigDecimal.valueOf(value.toLong))
    def fromDecimal(value: BigDecimal): BigDecimal = wrap(value.bigDecimal.round(context))
    def add(a: BigDecimal, b: BigDecimal): BigDecimal = wrap(a.bigDecimal.add(b.bigDecimal, context))
    def subtract(a: BigDecimal, b: BigDecimal): BigDecimal = wrap(a.bigDecimal.subtract(b.bigDecimal, context))
    def multiply(a: BigDecimal, b: BigDecimal): BigDecimal = wrap(a.bigDecimal.multiply(b.bigDecimal, context))
    def divide(a: BigDecimal, b: BigDecimal): BigDecimal = wrap(a.bigDecimal.divide(b.bigDecimal, context))
    def compare(a: BigDecimal, b: BigDecimal): Int = a.compare(b)

/** Exact storage/navigation operations; only non-terminating ratios need rounding. */
object DecimalMath:
  def exact(value: java.math.BigDecimal): BigDecimal = new BigDecimal(value, MathContext.UNLIMITED)
  def parse(text: String): BigDecimal = exact(new java.math.BigDecimal(text))
  def add(a: BigDecimal, b: BigDecimal): BigDecimal = exact(a.bigDecimal.add(b.bigDecimal))
  def subtract(a: BigDecimal, b: BigDecimal): BigDecimal = exact(a.bigDecimal.subtract(b.bigDecimal))
  def multiply(a: BigDecimal, b: BigDecimal): BigDecimal = exact(a.bigDecimal.multiply(b.bigDecimal))
  def divide(a: BigDecimal, b: BigDecimal, digits: Int = 50): BigDecimal =
    try exact(a.bigDecimal.divide(b.bigDecimal))
    catch case _: ArithmeticException =>
      exact(a.bigDecimal.divide(b.bigDecimal, new MathContext(digits, RoundingMode.HALF_EVEN)))
  def ratio(numerator: Int, denominator: Int): BigDecimal = divide(BigDecimal(numerator), BigDecimal(denominator))

enum Precision:
  case DoublePrecision
  case DecimalPrecision(digits: Int)

  def notice: Option[String] = this match
    case DoublePrecision => None
    case DecimalPrecision(digits) => Some(s"Double resolution exceeded — using BigDecimal ($digits digits).")

object Precision:
  private def exponent(value: BigDecimal): Int =
    if value == 0 then 0 else value.bigDecimal.precision - value.bigDecimal.scale - 1

  def select(bounds: Bounds, width: Int, height: Int, iterations: Int,
      minimum: Precision = Precision.DoublePrecision): Precision =
    val magnitude = List(bounds.xMin, bounds.xMax, bounds.yMin, bounds.yMax).map(v => exponent(v.abs)).max.max(0)
    val span = exponent(bounds.width).min(exponent(bounds.height))
    val pixelDigits = math.ceil(math.log10(width.max(height).max(1).toDouble)).toInt
    val iterationDigits = math.ceil(math.log10(iterations.max(1).toDouble)).toInt
    val needed = (magnitude - span + pixelDigits + iterationDigits + 24).max(50)
    minimum match
      case Precision.DecimalPrecision(digits) => Precision.DecimalPrecision(needed.max(digits))
      case _ if bounds.hasResolution(width, height) => Precision.DoublePrecision
      case _ => Precision.DecimalPrecision(needed)

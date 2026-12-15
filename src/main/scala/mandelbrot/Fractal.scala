package mandelbrot

import scala.annotation.tailrec
import cats.effect.IO

final case class Complex[+A](re: A, im: A):
  def map[B](f: A => B): Complex[B] = Complex(f(re), f(im))

/** Decimal bounds preserve navigation/history precision even while rendering with Double. */
final case class Bounds(xMin: BigDecimal, xMax: BigDecimal, yMin: BigDecimal, yMax: BigDecimal):
  import DecimalMath.{add, subtract, multiply, divide}
  def width: BigDecimal = subtract(xMax, xMin)
  def height: BigDecimal = subtract(yMax, yMin)
  def valid: Boolean = width > 0 && height > 0
  def hasResolution(pixelWidth: Int, pixelHeight: Int): Boolean =
    def resolved(low: BigDecimal, high: BigDecimal, pixels: Int): Boolean =
      val scale = low.abs.max(high.abs).max(BigDecimal(1)).toDouble
      val spacing = 8 * math.ulp(scale)
      pixels > 0 && scale.isFinite && scale <= 1e150 && spacing.isFinite &&
        divide(subtract(high, low), BigDecimal(pixels)) >= BigDecimal(spacing)
    valid && resolved(xMin, xMax, pixelWidth) && resolved(yMin, yMax, pixelHeight)
  def at(u: BigDecimal, v: BigDecimal): Complex[BigDecimal] =
    Complex(add(xMin, multiply(u, width)), subtract(yMax, multiply(v, height)))
  def at(u: Double, v: Double): Complex[BigDecimal] = at(BigDecimal.decimal(u), BigDecimal.decimal(v))
  def zoomOut: Bounds =
    Bounds(subtract(xMin, divide(width, BigDecimal(2))), add(xMax, divide(width, BigDecimal(2))),
      subtract(yMin, divide(height, BigDecimal(2))), add(yMax, divide(height, BigDecimal(2))))
  def pan(du: BigDecimal, dv: BigDecimal): Bounds =
    val dx = multiply(-du, width)
    val dy = multiply(dv, height)
    Bounds(add(xMin, dx), add(xMax, dx), add(yMin, dy), add(yMax, dy))
  def pan(du: Double, dv: Double): Bounds = pan(BigDecimal.decimal(du), BigDecimal.decimal(dv))
  def zoom(u0: BigDecimal, v0: BigDecimal, u1: BigDecimal, v1: BigDecimal): Bounds =
    val a = at(u0.min(u1), v0.max(v1))
    val b = at(u0.max(u1), v0.min(v1))
    Bounds(a.re, b.re, a.im, b.im)
  def zoom(u0: Double, v0: Double, u1: Double, v1: Double): Bounds =
    zoom(BigDecimal.decimal(u0), BigDecimal.decimal(v0), BigDecimal.decimal(u1), BigDecimal.decimal(v1))

object Bounds:
  val mandelbrot: Bounds = Bounds(BigDecimal("-2.5"), BigDecimal(1), BigDecimal("-1.5"), BigDecimal("1.5"))
  val julia: Bounds = Bounds(BigDecimal(-2), BigDecimal(2), BigDecimal(-2), BigDecimal(2))

enum Fractal[+A]:
  case Mandelbrot
  case Julia(c: Complex[A])

  def map[B](f: A => B): Fractal[B] = this match
    case Mandelbrot => Mandelbrot
    case Julia(c) => Julia(c.map(f))

object FractalMath:
  private final case class Orbit[A](re: A, im: A, iteration: Int)

  def escape[A](z: Complex[A], c: Complex[A], limit: Int)(using r: Real[A]): Option[Int] =
    escape(z, c, limit, r.fromInt(4))

  /** One recurrence implementation for both arithmetic backends. */
  def escape[A](z: Complex[A], c: Complex[A], limit: Int, radiusSquared: A)(using r: Real[A]): Option[Int] =
    advance(Orbit(z.re, z.im, 0), c, limit, radiusSquared, Int.MaxValue).toOption.flatten

  /** Resume a bounded number of iterations; both the pure and cooperative APIs use this kernel. */
  private def advance[A](orbit: Orbit[A], c: Complex[A], limit: Int, radiusSquared: A, budget: Int)
      (using r: Real[A]): Either[Orbit[A], Option[Int]] =
    val two = r.fromInt(2)
    @tailrec
    def loop(re: A, im: A, n: Int, remaining: Int): Either[Orbit[A], Option[Int]] =
      val rr = r.multiply(re, re)
      val ii = r.multiply(im, im)
      if r.compare(r.add(rr, ii), radiusSquared) > 0 then Right(Some(n))
      else if n >= limit then Right(None)
      else if remaining <= 0 then Left(Orbit(re, im, n))
      else loop(r.add(r.subtract(rr, ii), c.re), r.add(r.multiply(two, r.multiply(re, im)), c.im), n + 1, remaining - 1)
    loop(orbit.re, orbit.im, orbit.iteration, budget)

  /** Yield between pixels and at most every 128 iterations within an expensive pixel. */
  def iterationsIO[A](point: Complex[A], fractal: Fractal[A], limit: Int)(using r: Real[A]): IO[Option[Int]] =
    IO.cede *> IO.defer {
      val (initial, c, radius) = fractal match
        case Fractal.Mandelbrot => (Orbit(r.fromInt(0), r.fromInt(0), 0), point, r.fromInt(4))
        case Fractal.Julia(c) =>
          val magnitude = r.add(r.multiply(c.re, c.re), r.multiply(c.im, c.im))
          val four = r.fromInt(4)
          (Orbit(point.re, point.im, 0), c, if r.compare(magnitude, four) > 0 then magnitude else four)
      def resume(orbit: Orbit[A]): IO[Option[Int]] =
        IO(advance(orbit, c, limit, radius, 128)).flatMap {
          case Right(result) => IO.pure(result)
          case Left(next) => IO.cede *> resume(next)
        }
      resume(initial)
    }

  def iterations[A](point: Complex[A], fractal: Fractal[A], limit: Int)(using r: Real[A]): Option[Int] = fractal match
    case Fractal.Mandelbrot => escape(Complex(r.fromInt(0), r.fromInt(0)), point, limit)
    case Fractal.Julia(c) =>
      val magnitude = r.add(r.multiply(c.re, c.re), r.multiply(c.im, c.im))
      val four = r.fromInt(4)
      escape(point, c, limit, if r.compare(magnitude, four) > 0 then magnitude else four)

  def color(escaped: Option[Int]): Int = escaped match
    case None => 0xff000000
    case Some(n) => java.awt.Color.HSBtoRGB((0.58 + n * 0.025).toFloat, 0.8f, 0.95f)

final case class Viewport(x: Int, y: Int, width: Int, height: Int):
  def contains(px: Int, py: Int): Boolean =
    px >= x && py >= y && px < x + width && py < y + height
  def normalized(px: Int, py: Int): (BigDecimal, BigDecimal) =
    (DecimalMath.ratio((px - x).max(0).min(width), width), DecimalMath.ratio((py - y).max(0).min(height), height))

object Viewport:
  def fit(panelWidth: Int, panelHeight: Int, bounds: Bounds): Viewport =
    val pw = panelWidth.max(1)
    val ph = panelHeight.max(1)
    // Only the dimensionless aspect ratio is converted for screen geometry.
    val ratio = DecimalMath.divide(bounds.width, bounds.height).toDouble
    val (w, h) =
      if ratio >= pw.toDouble / ph then (pw, (pw / ratio).toInt.max(1).min(ph))
      else ((ph * ratio).toInt.max(1).min(pw), ph)
    Viewport((panelWidth - w) / 2, (panelHeight - h) / 2, w, h)

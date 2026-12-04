package mandelbrot

import scala.annotation.tailrec

final case class Complex(re: Double, im: Double)

final case class Bounds(xMin: Double, xMax: Double, yMin: Double, yMax: Double):
  def width: Double = xMax - xMin
  def height: Double = yMax - yMin
  def valid: Boolean =
    List(xMin, xMax, yMin, yMax, width, height).forall(_.isFinite) && width > 0 && height > 0
  /** Keep each pixel step at least eight Double spacings apart, with a unit-scale floor
    * because the fractal recurrence itself also operates at that scale.
    */
  def hasResolution(pixelWidth: Int, pixelHeight: Int): Boolean =
    def resolved(low: Double, high: Double, pixels: Int): Boolean =
      val scale = math.abs(low).max(math.abs(high)).max(1.0)
      val step = (high - low) / pixels
      pixels > 0 && step.isFinite && step >= 8 * math.ulp(scale)
    valid && resolved(xMin, xMax, pixelWidth) && resolved(yMin, yMax, pixelHeight)
  def at(u: Double, v: Double): Complex = Complex(xMin + u * width, yMax - v * height)
  def zoomOut: Bounds =
    Bounds(xMin - width / 2, xMax + width / 2, yMin - height / 2, yMax + height / 2)
  /** Drag distances as fractions of the viewport; the image follows the mouse. */
  def pan(du: Double, dv: Double): Bounds =
    val dx = -du * width
    val dy = dv * height
    Bounds(xMin + dx, xMax + dx, yMin + dy, yMax + dy)
  def zoom(u0: Double, v0: Double, u1: Double, v1: Double): Bounds =
    val a = at(u0.min(u1), v0.max(v1))
    val b = at(u0.max(u1), v0.min(v1))
    Bounds(a.re, b.re, a.im, b.im)

object Bounds:
  val mandelbrot: Bounds = Bounds(-2.5, 1.0, -1.5, 1.5)
  val julia: Bounds = Bounds(-2, 2, -2, 2)

enum Fractal:
  case Mandelbrot
  case Julia(c: Complex)

object FractalMath:
  /** None means no escape was observed within the iteration budget. */
  def escape(z: Complex, c: Complex, limit: Int, radiusSquared: Double = 4): Option[Int] =
    @tailrec
    def loop(re: Double, im: Double, n: Int): Option[Int] =
      if re * re + im * im > radiusSquared then Some(n)
      else if n >= limit then None
      else loop(re * re - im * im + c.re, 2 * re * im + c.im, n + 1)
    loop(z.re, z.im, 0)

  def iterations(point: Complex, fractal: Fractal, limit: Int): Option[Int] = fractal match
    case Fractal.Mandelbrot => escape(Complex(0, 0), point, limit)
    case Fractal.Julia(c) => escape(point, c, limit, 4.0.max(c.re * c.re + c.im * c.im))

  def color(escaped: Option[Int]): Int = escaped match
    case None => 0xff000000
    case Some(n) => java.awt.Color.HSBtoRGB((0.58 + n * 0.025).toFloat, 0.8f, 0.95f)

final case class Viewport(x: Int, y: Int, width: Int, height: Int):
  def contains(px: Int, py: Int): Boolean =
    px >= x && py >= y && px < x + width && py < y + height
  def normalized(px: Int, py: Int): (Double, Double) =
    (((px - x).toDouble / width).max(0).min(1), ((py - y).toDouble / height).max(0).min(1))

object Viewport:
  def fit(panelWidth: Int, panelHeight: Int, bounds: Bounds): Viewport =
    val scale = (panelWidth.max(1) / bounds.width).min(panelHeight.max(1) / bounds.height)
    val w = (bounds.width * scale).toInt.max(1).min(panelWidth.max(1))
    val h = (bounds.height * scale).toInt.max(1).min(panelHeight.max(1))
    Viewport((panelWidth - w) / 2, (panelHeight - h) / 2, w, h)

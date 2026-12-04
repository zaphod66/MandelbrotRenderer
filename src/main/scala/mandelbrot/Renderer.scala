package mandelbrot

import cats.effect.IO
import cats.effect.syntax.all.*
import cats.syntax.all.*
import java.awt.image.BufferedImage

object Renderer:
  val parallelism: Int = (Runtime.getRuntime.availableProcessors() - 2).max(1)

  def render(bounds: Bounds, fractal: Fractal[BigDecimal], limit: Int, width: Int, height: Int,
      minimum: Precision = Precision.DoublePrecision): IO[BufferedImage] =
    Precision.select(bounds, width, height, limit, minimum) match
      case Precision.DoublePrecision => renderWith[Double](bounds, fractal, limit, width, height)
      case Precision.DecimalPrecision(digits) =>
        given Real[BigDecimal] = Real.decimal(digits)
        renderWith[BigDecimal](bounds, fractal, limit, width, height)

  private def renderWith[A](bounds: Bounds, fractal: Fractal[BigDecimal], limit: Int, width: Int, height: Int)
      (using r: Real[A]): IO[BufferedImage] =
    val xMin = r.fromDecimal(bounds.xMin)
    val yMax = r.fromDecimal(bounds.yMax)
    val spanX = r.fromDecimal(bounds.width)
    val spanY = r.fromDecimal(bounds.height)
    val kind = fractal.map(r.fromDecimal)
    val xs = Vector.tabulate(width) { x =>
      r.add(xMin, r.multiply(r.divide(r.fromInt(2 * x + 1), r.fromInt(2 * width)), spanX))
    }
    (0 until height).toList.parTraverseN(parallelism) { y =>
      IO.cede *> IO {
        val imaginary = r.subtract(yMax, r.multiply(r.divide(r.fromInt(2 * y + 1), r.fromInt(2 * height)), spanY))
        Array.tabulate(width) { x =>
          FractalMath.color(FractalMath.iterations(Complex(xs(x), imaginary), kind, limit))
        }
      }
    }.flatMap { rows =>
      IO {
        val image = new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB)
        rows.zipWithIndex.foreach { (row, y) => image.setRGB(0, y, width, 1, row, 0, width) }
        image
      }
    }

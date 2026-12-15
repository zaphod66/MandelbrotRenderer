package mandelbrot

import cats.effect.IO
import cats.effect.syntax.all.*
import cats.syntax.all.*
import java.awt.image.BufferedImage

object Renderer:
  val parallelism: Int = (Runtime.getRuntime.availableProcessors() - 2).max(1)

  def render(bounds: Bounds, fractal: Fractal[BigDecimal], limit: Int, width: Int, height: Int,
      minimum: Precision = Precision.DoublePrecision): IO[BufferedImage] =
    IO.defer {
      require(bounds.valid && width > 0 && height > 0 && limit > 0, "Invalid render settings")
      Precision.select(bounds, width, height, limit, minimum) match
        case Precision.DoublePrecision => renderWith[Double](bounds, fractal, limit, width, height)
        case Precision.DecimalPrecision(digits) =>
          given Real[BigDecimal] = Real.decimal(digits)
          renderWith[BigDecimal](bounds, fractal, limit, width, height)
    }

  private def renderWith[A](bounds: Bounds, fractal: Fractal[BigDecimal], limit: Int, width: Int, height: Int)
      (using r: Real[A]): IO[BufferedImage] =
    val xMin = r.fromDecimal(bounds.xMin)
    val yMax = r.fromDecimal(bounds.yMax)
    val spanX = r.fromDecimal(bounds.width)
    val spanY = r.fromDecimal(bounds.height)
    val kind = fractal.map(r.fromDecimal)
    Vector.range(0, width).traverse { x =>
      val coordinate = IO(r.add(xMin, r.multiply(r.divide(r.fromInt(2 * x + 1), r.fromInt(2 * width)), spanX)))
      if x % 32 == 0 then IO.cede *> coordinate else coordinate
    }.flatMap { xs =>
      (0 until height).toList.parTraverseN(parallelism) { y =>
        IO {
          val imaginary = r.subtract(yMax, r.multiply(r.divide(r.fromInt(2 * y + 1), r.fromInt(2 * height)), spanY))
          (imaginary, new Array[Int](width))
        }.flatMap { (imaginary, row) =>
          def pixel(x: Int): IO[Array[Int]] =
            if x >= width then IO.pure(row)
            else FractalMath.iterationsIO(Complex(xs(x), imaginary), kind, limit).flatMap { escaped =>
              IO { row(x) = FractalMath.color(escaped) } *> IO.defer(pixel(x + 1))
            }
          pixel(0)
        }
      }
    }.flatMap { rows =>
      IO(new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB)).flatMap { image =>
        rows.zipWithIndex.traverse_ { (row, y) =>
          val copy = IO(image.setRGB(0, y, width, 1, row, 0, width))
          if y % 8 == 0 then IO.cede *> copy else copy
        }.as(image)
      }
    }

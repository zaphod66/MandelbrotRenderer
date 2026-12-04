package mandelbrot

import cats.effect.IO
import cats.effect.syntax.all.*
import cats.syntax.all.*
import java.awt.image.BufferedImage

object Renderer:
  def render(bounds: Bounds, fractal: Fractal, limit: Int, width: Int, height: Int): IO[BufferedImage] =
    val workers = Runtime.getRuntime.availableProcessors().max(1).min(8)
    // Independent immutable rows; cancellation and fairness between rows.
    (0 until height).toList.parTraverseN(workers) { y =>
      IO.cede *> IO {
        Array.tabulate(width) { x =>
          val point = bounds.at((x + 0.5) / width, (y + 0.5) / height)
          FractalMath.color(FractalMath.iterations(point, fractal, limit))
        }
      }
    }.flatMap { rows =>
      IO {
        val image = new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB)
        rows.zipWithIndex.foreach { (row, y) => image.setRGB(0, y, width, 1, row, 0, width) }
        image
      }
    }

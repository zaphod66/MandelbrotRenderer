package mandelbrot

import cats.effect.{Deferred, IO, IOApp, Resource}
import cats.effect.std.{Dispatcher, NonEmptyHotswap, Queue}
import cats.syntax.all.*
import javax.swing.SwingUtilities

object Edt:
  def apply[A](action: => A): IO[A] = IO.async_ { callback =>
    SwingUtilities.invokeLater(() => callback(Either.catchNonFatal(action)))
  }

final case class RenderRequest(work: IO[Unit])

object Main extends IOApp.Simple:
  override protected def computeWorkerThreadCount: Int = Renderer.parallelism

  private def worker(queue: Queue[IO, RenderRequest]): Resource[IO, Unit] =
    NonEmptyHotswap.empty[IO, Unit].flatMap { slot =>
      val loop = queue.take.flatMap { request =>
        slot.swap(Resource.make(request.work.start)(_.cancel).as(Option(())))
      }.foreverM
      Resource.make(loop.start)(_.cancel).void
    }

  def run: IO[Unit] =
    (for
      dispatcher <- Dispatcher.sequential[IO]
      mandelbrot <- Resource.eval(Queue.unbounded[IO, RenderRequest])
      julia <- Resource.eval(Queue.unbounded[IO, RenderRequest])
      closed <- Resource.eval(Deferred[IO, Unit])
      ui <- Resource.make(Edt(new Explorer(dispatcher, mandelbrot, julia, closed)))(ui => Edt(ui.dispose()))
      _ <- worker(mandelbrot)
      _ <- worker(julia)
      _ <- Resource.eval(Edt(ui.show()))
    yield closed).use(_.get)

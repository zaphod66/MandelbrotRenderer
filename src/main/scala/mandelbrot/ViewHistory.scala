package mandelbrot

final case class ViewSettings(bounds: Bounds, maxIterations: Int)

/** Committed views only: a complete pan gesture occupies one history entry. */
final case class ViewHistory(current: ViewSettings, previous: List[ViewSettings] = Nil):
  def moveTo(next: ViewSettings): ViewHistory =
    if next == current then this
    else ViewHistory(next, (current :: previous).take(5))

  def back: ViewHistory = previous match
    case head :: tail => ViewHistory(head, tail)
    case Nil => this

object ViewSettings:
  val default: ViewSettings = ViewSettings(Bounds.mandelbrot, 100)

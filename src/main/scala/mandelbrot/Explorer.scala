package mandelbrot

import cats.effect.{Deferred, IO}
import cats.effect.std.{Dispatcher, Queue}
import cats.syntax.all.*
import java.awt.{BasicStroke, BorderLayout, Color, Cursor, Dimension, FlowLayout, Font, Graphics, Graphics2D, Point, Rectangle}
import java.awt.event.{ComponentAdapter, ComponentEvent, MouseAdapter, MouseEvent, WindowAdapter, WindowEvent}
import java.awt.image.BufferedImage
import javax.swing.{BorderFactory, JButton, JFrame, JLabel, JOptionPane, JPanel, JTextField, JToggleButton, SwingUtilities, Timer, WindowConstants}
import javax.swing.plaf.basic.BasicToggleButtonUI

/** All mutable UI state is confined to Swing's event dispatch thread. */
final class FractalPanel(initial: Bounds) extends JPanel:
  var complexBounds: Bounds = initial
  var image: Option[BufferedImage] = None
  var selection: Option[Rectangle] = None
  var imageOffset: Point = new Point(0, 0)
  setBackground(new Color(28, 28, 32))
  setPreferredSize(new Dimension(840, 720))

  def viewport: Viewport = Viewport.fit(getWidth, getHeight, complexBounds)

  override def paintComponent(g: Graphics): Unit =
    super.paintComponent(g)
    val v = viewport
    image.foreach { img =>
      val copy = g.create()
      try
        copy.clipRect(v.x, v.y, v.width, v.height)
        copy.drawImage(img, v.x + imageOffset.x, v.y + imageOffset.y, v.width, v.height, null)
      finally copy.dispose()
    }
    selection.foreach { rect =>
      val copy = g.create().asInstanceOf[Graphics2D]
      try
        copy.setColor(new Color(255, 255, 255, 45))
        copy.fill(rect)
        copy.setColor(Color.WHITE)
        copy.setStroke(new BasicStroke(1.5f))
        copy.draw(rect)
      finally copy.dispose()
    }

final class Explorer(
    dispatcher: Dispatcher[IO],
    mandelbrotQueue: Queue[IO, RenderRequest],
    juliaQueue: Queue[IO, RenderRequest],
    closed: Deferred[IO, Unit]
):
  private val mainFrame = new JFrame("Mandelbrot Explorer")
  private val juliaFrame = new JFrame("Julia Set")
  private val mainPanel = new FractalPanel(Bounds.mandelbrot)
  private val juliaPanel = new FractalPanel(Bounds.julia)
  private val status = new JLabel("Hover for Julia; drag a rectangle to zoom.")
  private val pointerStatus = new JLabel("x = —   y = —")
  pointerStatus.setFont(new Font(Font.MONOSPACED, Font.PLAIN, pointerStatus.getFont.getSize))
  private val juliaStatus = new JLabel("c = 0 + 0i")
  juliaStatus.setFont(new Font(Font.MONOSPACED, Font.PLAIN, juliaStatus.getFont.getSize))
  private val fields = List("x-min", "x-max", "y-min", "y-max", "iterations").map(_ => new JTextField(9))
  private var displayedCoordinates = List.empty[String]
  private var history = ViewHistory(ViewSettings.default)
  private def maxIterations: Int = history.current.maxIterations
  private val backButton = new JButton("Back")
  backButton.setEnabled(false)
  private var parameter = Complex[BigDecimal](BigDecimal(0), BigDecimal(0))
  private var pendingParameter: Option[Complex[BigDecimal]] = None
  private var dragStart: Option[Point] = None
  private var panStart: Option[(Point, Bounds, Viewport)] = None
  private val panButton = new JToggleButton("Pan")
  private var mainGeneration = 0L
  private var juliaGeneration = 0L
  private var disposed = false
  private var navigationNotice: Option[String] = None

  private def currentPrecision: Precision =
    val viewport = mainPanel.viewport
    Precision.select(mainPanel.complexBounds, viewport.width, viewport.height, maxIterations)

  private def updatePrecisionNotice(): Unit =
    navigationNotice = currentPrecision.notice

  private def updatePointer(point: Point): Unit =
    val viewport = mainPanel.viewport
    if viewport.contains(point.x, point.y) then
      val (u, v) = viewport.normalized(point.x, point.y)
      val coordinate = mainPanel.complexBounds.at(u, v)
      pointerStatus.setText(s"x = ${CoordinateFormat.padded(coordinate.re)}   y = ${CoordinateFormat.padded(coordinate.im)}")
      pointerStatus.setToolTipText(s"x = ${coordinate.re}; y = ${coordinate.im}")
    else
      pointerStatus.setText("x = —   y = —")
      pointerStatus.setToolTipText(null)

  private def updateJuliaStatus(iterations: Int, rendering: Boolean): Unit =
    val sign = if parameter.im < 0 then "−" else "+"
    val suffix = s"i; $iterations iterations" + (if rendering then " — rendering…" else "")
    juliaStatus.setText(s"c = ${CoordinateFormat.padded(parameter.re)} $sign ${CoordinateFormat.padded(parameter.im.abs)}$suffix")
    juliaStatus.setToolTipText(s"c = ${parameter.re} $sign ${parameter.im.abs}i")

  private def submit(panel: FractalPanel, fractal: Fractal[BigDecimal], isJulia: Boolean): Unit =
    if !disposed && panel.getWidth > 0 && panel.getHeight > 0 then
      val generation = if isJulia then
        juliaGeneration += 1
        juliaGeneration
      else
        mainGeneration += 1
        mainGeneration
      val v = panel.viewport
      val bounds = panel.complexBounds
      val iterations = maxIterations
      val label = if isJulia then juliaStatus else status
      if isJulia then updateJuliaStatus(iterations, rendering = true)
      else
        updatePrecisionNotice()
        label.setText(navigationNotice.fold("Rendering…")(_ + " Rendering…"))
      val task = Renderer.render(bounds, fractal, iterations, v.width, v.height, currentPrecision).attempt.flatMap { result =>
        Edt {
          val current = if isJulia then juliaGeneration else mainGeneration
          if !disposed && generation == current then result match
            case Right(image) =>
              panel.image = Some(image)
              panel.repaint()
              if isJulia then updateJuliaStatus(iterations, rendering = false)
              else label.setText(navigationHint)
            case Left(error) => label.setText(s"Rendering failed: ${error.getMessage}")
        }
      }
      val queue = if isJulia then juliaQueue else mandelbrotQueue
      dispatcher.unsafeRunAndForget(queue.offer(RenderRequest(task)))

  private def renderMain(): Unit = submit(mainPanel, Fractal.Mandelbrot, false)
  private def renderJulia(): Unit = submit(juliaPanel, Fractal.Julia(parameter), true)

  private def showCurrentView(): Unit =
    clearDrag()
    pendingParameter = None
    mainPanel.complexBounds = history.current.bounds
    mainPanel.image = None
    syncFields()
    backButton.setEnabled(history.previous.nonEmpty)
    backButton.setToolTipText(s"Restore the previous bounds and iterations (${history.previous.size} available).")
    mainPanel.repaint()
    renderMain()
    renderJulia()

  private def changeView(next: ViewSettings): Unit =
    if next.bounds.valid then
      history = history.moveTo(next)
      showCurrentView()
    else
      status.setText("Invalid coordinate bounds; this view is unchanged.")

  private def navigationHint: String =
    navigationNotice.getOrElse {
      if panButton.isSelected then "Pan: hold the left mouse button and drag to move the view."
      else "Hover for Julia; drag a rectangle to zoom. Enable Pan to move the view."
    }

  private def clearDrag(): Unit =
    dragStart = None
    panStart = None
    mainPanel.selection = None
    mainPanel.imageOffset = new Point(0, 0)

  private def updatePan(end: Point): Unit =
    panStart.foreach { (start, bounds, viewport) =>
      val dx = end.x - start.x
      val dy = end.y - start.y
      val next = bounds.pan(DecimalMath.ratio(dx, viewport.width), DecimalMath.ratio(dy, viewport.height))
      if next.valid then
        mainPanel.complexBounds = next
        mainPanel.imageOffset = new Point(dx, dy)
        syncFields()
        updatePrecisionNotice()
        status.setText(navigationHint)
        mainPanel.repaint()
    }

  private def syncFields(): Unit =
    val b = mainPanel.complexBounds
    displayedCoordinates = fields.take(4).zip(List(b.xMin, b.xMax, b.yMin, b.yMax)).map { (field, value) =>
      val insets = field.getInsets
      val width = (if field.getWidth > 0 then field.getWidth else field.getPreferredSize.width) - insets.left - insets.right - 4
      val metrics = field.getFontMetrics(field.getFont)
      val text = CoordinateFormat.format(value, s => metrics.stringWidth(s) <= width)
      field.setText(text)
      field.setCaretPosition(0)
      field.setToolTipText(value.toString)
      text
    }
    fields(4).setText(maxIterations.toString)

  private def readCoordinate(index: Int, original: BigDecimal): Option[BigDecimal] =
    CoordinateFormat.parse(fields(index).getText, displayedCoordinates(index), original)

  private def applyFields(): Unit =
    val current = mainPanel.complexBounds
    val parsed = for
      x0 <- readCoordinate(0, current.xMin)
      x1 <- readCoordinate(1, current.xMax)
      y0 <- readCoordinate(2, current.yMin)
      y1 <- readCoordinate(3, current.yMax)
      iterations <- fields(4).getText.trim.toIntOption
      b = Bounds(x0, x1, y0, y1)
      if b.valid && iterations > 0 && iterations <= 1000000
    yield (b, iterations)
    parsed match
      case None => JOptionPane.showMessageDialog(mainFrame,
        "Enter finite increasing bounds and an iteration count between 1 and 1,000,000.",
        "Invalid settings", JOptionPane.ERROR_MESSAGE)
      case Some((bounds, iterations)) =>
        changeView(ViewSettings(bounds, iterations))

  // Shrink the dragged rectangle to the viewport aspect ratio, in every drag direction.
  private def dragRectangle(end: Point): Option[Rectangle] = dragStart.map { start =>
    val v = mainPanel.viewport
    val ex = end.x.max(v.x).min(v.x + v.width)
    val ey = end.y.max(v.y).min(v.y + v.height)
    val dx = ex - start.x
    val dy = ey - start.y
    val ratio = v.width.toDouble / v.height
    val w = math.abs(dx).toDouble.min(math.abs(dy) * ratio)
    val h = w / ratio
    val x = if dx < 0 then start.x - w.toInt else start.x
    val y = if dy < 0 then start.y - h.toInt else start.y
    new Rectangle(x, y, w.toInt, h.toInt)
  }

  private val mouse = new MouseAdapter:
    override def mouseMoved(e: MouseEvent): Unit =
      updatePointer(e.getPoint)
      val v = mainPanel.viewport
      if v.contains(e.getX, e.getY) then
        val (u, w) = v.normalized(e.getX, e.getY)
        pendingParameter = Some(mainPanel.complexBounds.at(u, w))
    override def mousePressed(e: MouseEvent): Unit =
      if SwingUtilities.isLeftMouseButton(e) && mainPanel.viewport.contains(e.getX, e.getY) then
        if panButton.isSelected then
          panStart = Some((e.getPoint, mainPanel.complexBounds, mainPanel.viewport))
          mainGeneration += 1 // Do not replace the image used for the drag preview.
        else dragStart = Some(e.getPoint)
        pendingParameter = None
    override def mouseDragged(e: MouseEvent): Unit =
      if panStart.nonEmpty then updatePan(e.getPoint)
      else mainPanel.selection = dragRectangle(e.getPoint)
      updatePointer(e.getPoint)
      mainPanel.repaint()
    override def mouseExited(e: MouseEvent): Unit =
      pointerStatus.setText("x = —   y = —")
      pointerStatus.setToolTipText(null)
    override def mouseReleased(e: MouseEvent): Unit =
      if panStart.nonEmpty then
        updatePan(e.getPoint)
        changeView(ViewSettings(mainPanel.complexBounds, maxIterations))
      else
        dragRectangle(e.getPoint).filter(r => r.width >= 5 && r.height >= 5).foreach { r =>
          val v = mainPanel.viewport
          val (u0, v0) = v.normalized(r.x, r.y)
          val (u1, v1) = v.normalized(r.x + r.width, r.y + r.height)
          val next = mainPanel.complexBounds.zoom(u0, v0, u1, v1)
          changeView(ViewSettings(next, maxIterations))
        }
        clearDrag()
      updatePointer(e.getPoint)
      mainPanel.repaint()

  mainPanel.addMouseListener(mouse)
  mainPanel.addMouseMotionListener(mouse)

  private val hoverTimer = new Timer(120, _ =>
    pendingParameter.foreach { c =>
      pendingParameter = None
      if c != parameter then
        parameter = c
        renderJulia()
    }
  )

  private def resizeTimer(panel: FractalPanel, isJulia: Boolean): Timer =
    val timer = new Timer(180, _ =>
      if isJulia then renderJulia()
      else if panStart.isEmpty then
        renderMain()
        renderJulia()
    )
    timer.setRepeats(false)
    panel.addComponentListener(new ComponentAdapter:
      override def componentResized(e: ComponentEvent): Unit =
        if isJulia then juliaGeneration += 1 else mainGeneration += 1
        timer.restart()
    )
    timer

  private val mainResize = resizeTimer(mainPanel, false)
  private val juliaResize = resizeTimer(juliaPanel, true)
  private val controls = new JPanel(new FlowLayout(FlowLayout.LEFT))
  List("x-min", "x-max", "y-min", "y-max", "iterations").zip(fields).foreach { (name, field) =>
    controls.add(new JLabel(name))
    controls.add(field)
    field.addActionListener(_ => applyFields())
  }
  private val renderButton = new JButton("Render")
  renderButton.addActionListener(_ => applyFields())
  controls.add(renderButton)
  backButton.addActionListener { _ =>
    navigationNotice = None
    history = history.back
    showCurrentView()
  }
  controls.add(backButton)
  private val zoomOutButton = new JButton("Zoom Out (2×)")
  zoomOutButton.addActionListener { _ =>
    val next = mainPanel.complexBounds.zoomOut
    if next.valid then
      changeView(ViewSettings(next, maxIterations))
    else status.setText("Cannot zoom out further: invalid coordinate range.")
  }
  controls.add(zoomOutButton)
  // Explicit styling also works on macOS, where native buttons can ignore background colors.
  panButton.setUI(new BasicToggleButtonUI())
  panButton.setContentAreaFilled(false)
  panButton.setOpaque(true)
  private val panFont = panButton.getFont
  private val panBackground = panButton.getBackground
  private val panForeground = panButton.getForeground
  private def updatePanAppearance(): Unit =
    val active = panButton.isSelected
    panButton.setText(if active then "Pan: ON" else "Pan")
    panButton.setFont(if active then panFont.deriveFont(Font.BOLD) else panFont)
    panButton.setBackground(if active then new Color(0x15, 0x58, 0xA6) else panBackground)
    panButton.setForeground(if active then Color.WHITE else panForeground)
    panButton.setBorder(BorderFactory.createCompoundBorder(
      BorderFactory.createLineBorder(if active then new Color(0x08, 0x35, 0x70) else new Color(0x99, 0x99, 0x99), 2),
      BorderFactory.createEmptyBorder(3, 10, 3, 10)
    ))
    panButton.setToolTipText(if active then "Pan mode ON: drag to move the view. Click to return to rectangle zoom."
      else "Enable Pan mode to move the view by dragging.")
  // Reserve the active label's space so toggling never shifts the other controls.
  panButton.setSelected(true)
  updatePanAppearance()
  panButton.setPreferredSize(panButton.getPreferredSize)
  panButton.setSelected(false)
  updatePanAppearance()
  panButton.addItemListener(_ => updatePanAppearance())
  panButton.addActionListener { _ =>
    val wasPanning = panStart.nonEmpty
    if wasPanning then changeView(ViewSettings(mainPanel.complexBounds, maxIterations))
    else clearDrag()
    mainPanel.setCursor(Cursor.getPredefinedCursor(if panButton.isSelected then Cursor.HAND_CURSOR else Cursor.DEFAULT_CURSOR))
    status.setText(navigationHint)
    mainPanel.repaint()
  }
  controls.add(panButton)
  private val resetButton = new JButton("Reset")
  resetButton.addActionListener { _ =>
    changeView(ViewSettings.default)
  }
  controls.add(resetButton)
  mainFrame.add(controls, BorderLayout.NORTH)
  mainFrame.add(mainPanel, BorderLayout.CENTER)
  private val statusBar = new JPanel(new BorderLayout(12, 0))
  statusBar.add(status, BorderLayout.CENTER)
  statusBar.add(pointerStatus, BorderLayout.EAST)
  mainFrame.add(statusBar, BorderLayout.SOUTH)
  juliaFrame.add(juliaPanel, BorderLayout.CENTER)
  juliaFrame.add(juliaStatus, BorderLayout.SOUTH)
  mainFrame.setDefaultCloseOperation(WindowConstants.DO_NOTHING_ON_CLOSE)
  juliaFrame.setDefaultCloseOperation(WindowConstants.HIDE_ON_CLOSE)
  mainFrame.addWindowListener(new WindowAdapter:
    override def windowClosing(e: WindowEvent): Unit =
      dispatcher.unsafeRunAndForget(closed.complete(()).void)
  )
  private val juliaButton = new JButton("Show Julia")
  juliaButton.addActionListener(_ => juliaFrame.setVisible(true))
  controls.add(juliaButton)
  syncFields()

  def show(): Unit =
    mainFrame.pack()
    mainFrame.setLocationByPlatform(true)
    juliaFrame.pack()
    juliaFrame.setLocationByPlatform(true)
    mainFrame.setVisible(true)
    juliaFrame.setVisible(true)
    hoverTimer.start()
    renderMain()
    renderJulia()

  def dispose(): Unit =
    disposed = true
    List(hoverTimer, mainResize, juliaResize).foreach(_.stop())
    mainFrame.dispose()
    juliaFrame.dispose()

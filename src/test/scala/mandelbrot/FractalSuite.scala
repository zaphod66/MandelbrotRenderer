package mandelbrot

class FractalSuite extends munit.FunSuite:
  test("BigDecimal rendering lets an asynchronous timer resume within 100 milliseconds") {
    import cats.effect.{Deferred, IO}
    import cats.effect.unsafe.IORuntimeBuilder
    import scala.concurrent.ExecutionContext
    import scala.concurrent.duration.*
    import java.util.concurrent.Executors
    val compute = ExecutionContext.fromExecutorService(Executors.newSingleThreadExecutor())
    val runtime = IORuntimeBuilder().setCompute(compute, () => compute.shutdown()).build()
    try
      val latency = (for
        _ <- Renderer.render(Bounds.mandelbrot, Fractal.Mandelbrot, 10, 2, 2, Precision.DecimalPrecision(50))
        ready <- Deferred[IO, Unit]
        timer <- (for
          before <- IO.monotonic
          _ <- ready.complete(())
          _ <- IO.sleep(50.millis)
          after <- IO.monotonic
        yield after - before - 50.millis).start
        _ <- ready.get
        render <- Renderer.render(Bounds(-0.101, -0.099, -0.001, 0.001), Fractal.Mandelbrot,
          100000, 32, 1, Precision.DecimalPrecision(50)).start
        latency <- timer.joinWithNever.guarantee(render.cancel)
      yield latency).unsafeRunSync()(runtime)
      assert(latency < 100.millis, s"Timer resumed ${latency.toMillis} ms late during rendering")
    finally runtime.shutdown()
  }

  private def decimal(text: String): BigDecimal = DecimalMath.parse(text)
  private def decimalPoint(re: String, im: String = "0"): Complex[BigDecimal] = Complex(decimal(re), decimal(im))

  test("cooperative Double and BigDecimal calculations match pure results across chunk boundaries") {
    import cats.effect.unsafe.implicits.global
    val limits = List(1, 127, 128, 129, 255, 256, 257, 1000)
    val doublePoints = List(Complex[Double](0, 0), Complex[Double](-1, 0), Complex[Double](1, 0), Complex[Double](-0.75, 0.1))
    doublePoints.foreach { point => limits.foreach { limit =>
      assertEquals(FractalMath.iterationsIO(point, Fractal.Mandelbrot, limit).unsafeRunSync(),
        FractalMath.iterations(point, Fractal.Mandelbrot, limit))
    }}
    given Real[BigDecimal] = Real.decimal(90)
    val julia = Fractal.Julia(decimalPoint("0"))
    val decimalPoints = List(decimalPoint("0"), decimalPoint("1"),
      decimalPoint("1.0000000000000000000000000000000000000001"))
    decimalPoints.foreach { point => limits.foreach { limit =>
      assertEquals(FractalMath.iterationsIO(point, julia, limit).unsafeRunSync(),
        FractalMath.iterations(point, julia, limit))
    }}
  }

  test("Double is the default backend; resolution loss promotes to BigDecimal and adds a notice") {
    assertEquals(Precision.select(Bounds.mandelbrot, 800, 600, 100), Precision.DoublePrecision)
    val b = Bounds(decimal("-0.7500000000000000000000000000000000000001"), decimal("-0.75"),
      decimal("0.1"), decimal("0.1000000000000000000000000000000000000001"))
    val mode = Precision.select(b, 800, 600, 100)
    assert(mode.isInstanceOf[Precision.DecimalPrecision])
    assert(mode.notice.exists(_.contains("BigDecimal")))
    assertEquals(Precision.select(Bounds.mandelbrot, 800, 600, 100).notice, None)
  }
  test("precision increases with zoom depth, including spans below Double's exponent range") {
    val b = Bounds(decimal("-0.75"), DecimalMath.add(decimal("-0.75"), decimal("1e-400")),
      decimal("0.1"), DecimalMath.add(decimal("0.1"), decimal("1e-400")))
    val mode = Precision.select(b, 1000, 1000, 1000)
    mode match
      case Precision.DecimalPrecision(digits) => assert(digits >= 430)
      case _ => fail("Expected arbitrary precision")
    assertEquals(Viewport.fit(800, 600, b), Viewport(100, 0, 600, 600))
    assert(b.at(decimal("0.5"), decimal("0.5")).re > b.xMin)
    assert(b.zoomOut.valid)
    assertEquals(b.zoomOut.width, DecimalMath.multiply(b.width, BigDecimal(2)))
  }
  test("deep zoom, pan, parsing and Back preserve coordinates beyond 34 significant digits") {
    val a = decimal("-0.74364388703715100000000000000000000000000000000001")
    val b = Bounds(a, DecimalMath.add(a, decimal("1e-50")), decimal("0.1"),
      DecimalMath.add(decimal("0.1"), decimal("1e-50")))
    val zoomed = b.zoom(0.25, 0.25, 0.75, 0.75)
    assertEquals(zoomed.width, decimal("5e-51"))
    assertEquals(zoomed.height, decimal("5e-51"))
    val panned = zoomed.pan(decimal("0.25"), decimal("0.5"))
    assertEquals(panned.width, zoomed.width)
    assertEquals(panned.pan(decimal("-0.25"), decimal("-0.5")), zoomed)
    val formatted = CoordinateFormat.format(a, _.length <= 12)
    assertEquals(CoordinateFormat.parse(formatted, formatted, a), Some(a))
    assertEquals(CoordinateFormat.parse(a.toString, "different", BigDecimal(0)), Some(a))
    val history = ViewHistory(ViewSettings(b, 100)).moveTo(ViewSettings(zoomed, 200)).moveTo(ViewSettings(panned, 300))
    assertEquals(history.back.current, ViewSettings(zoomed, 200))
    assertEquals(history.back.back.current, ViewSettings(b, 100))
  }
  test("both arithmetic backends agree on known Mandelbrot and Julia cases") {
    given Real[BigDecimal] = Real.decimal(80)
    val points = List(Complex[Double](0, 0), Complex[Double](-1, 0), Complex[Double](1, 0), Complex[Double](2, 0), Complex[Double](-0.75, 0.1))
    val fractals = List(Fractal.Mandelbrot, Fractal.Julia(Complex[Double](-0.8, 0.156)))
    points.foreach { p => fractals.foreach { f =>
      assertEquals(FractalMath.iterations(p.map(BigDecimal.decimal), f.map(BigDecimal.decimal), 100),
        FractalMath.iterations(p, f, 100))
    }}
  }
  test("decimal kernels distinguish points that collapse to the same Double") {
    given Real[BigDecimal] = Real.decimal(90)
    val justOutside = decimalPoint("1.0000000000000000000000000000000000000001")
    assertEquals(justOutside.re.toDouble, 1.0)
    val julia = Fractal.Julia(decimalPoint("0"))
    assert(FractalMath.iterations(justOutside, julia, 200).nonEmpty)
    assertEquals(FractalMath.iterations(justOutside.map(_.toDouble), julia.map(_.toDouble), 200), None)
    val mandelbrot = decimalPoint("-2.0000000000000000000000000000000000000001")
    assert(FractalMath.iterations(mandelbrot, Fractal.Mandelbrot, 200).nonEmpty)
    assertEquals(FractalMath.iterations(mandelbrot.map(_.toDouble), Fractal.Mandelbrot, 200), None)
  }
  test("automatic decimal rendering resolves a deep Julia boundary without conversion to Double") {
    import cats.effect.unsafe.implicits.global
    val b = Bounds(decimal("1.0000000000000000000000000000000000000001"),
      decimal("1.0000000000000000000000000000000000000003"), decimal("-1e-60"), decimal("1e-60"))
    val image = Renderer.render(b, Fractal.Julia(decimalPoint("0")), 200, 3, 3).unsafeRunSync()
    assert((0 until 3).forall(x => (0 until 3).forall(y => image.getRGB(x, y) != 0xff000000)))
  }
  test("Julia inherits decimal precision from the Mandelbrot view") {
    val inherited = Precision.DecimalPrecision(90)
    assertEquals(Precision.select(Bounds.julia, 800, 800, 100, inherited), inherited)
    import cats.effect.unsafe.implicits.global
    val image = Renderer.render(Bounds(-0.5, 0.5, -0.5, 0.5), Fractal.Julia(decimalPoint("1")),
      3, 1, 1, inherited).unsafeRunSync()
    assert(image.getRGB(0, 0) != 0xff000000)
  }
  test("decimal Julia parameters retain information beyond Double precision") {
    given Real[BigDecimal] = Real.decimal(90)
    val julia = Fractal.Julia(decimalPoint("-2.0000000000000000000000000000000000000001"))
    val origin = decimalPoint("0")
    assert(FractalMath.iterations(origin, julia, 100).nonEmpty)
    assertEquals(FractalMath.iterations(origin.map(_.toDouble), julia.map(_.toDouble), 100), None)
  }
  test("zoom precision guard accepts normal views and rejects unresolved pixel steps") {
    assert(Bounds.mandelbrot.hasResolution(1000, 800))
    val narrow = Bounds(-0.75, -0.75 + 1e-14, 0.1, 0.1 + 1e-14)
    assert(narrow.valid)
    assert(!narrow.hasResolution(1000, 800))
    assert(!Bounds(-1e-100, 1e-100, -1e-100, 1e-100).hasResolution(1000, 800))
    assert(!Bounds(1, 1, -1, 1).hasResolution(1000, 800))
    assert(!Bounds.mandelbrot.hasResolution(0, 800))
  }
  test("precision guard considers both axes, coordinate magnitude and pixel resolution") {
    val step = 8 * math.ulp(1.0)
    val b = Bounds(0, step * 100, 0, step * 100)
    assert(b.hasResolution(100, 100))
    assert(!b.hasResolution(101, 100))
    assert(!b.hasResolution(100, 101))
    assert(!Bounds(1e10, 1e10 + 0.001, -1, 1).hasResolution(1000, 800))
  }
  test("repeated zooming stops at a view with distinct neighboring pixel coordinates") {
    val start = Bounds(-0.76, -0.74, 0.09, 0.11)
    val candidates = Iterator.iterate(start)(_.zoom(0.25, 0.25, 0.75, 0.75)).take(60).toList
    val accepted = candidates.takeWhile(_.hasResolution(800, 800))
    assert(accepted.nonEmpty)
    assert(accepted.size < candidates.size)
    val last = accepted.last
    val points = (0 until 800).map(i => last.at((i + 0.5) / 800, (i + 0.5) / 800))
    assert(points.sliding(2).forall(pair => pair(0).re < pair(1).re && pair(0).im > pair(1).im))
  }
  test("Julia coordinate displays retain trailing zeros and a constant length") {
    assertEquals(CoordinateFormat.padded(0.5), "0.5000000000")
    assertEquals(CoordinateFormat.padded(-0.5), "-0.500000000")
    List(0.0, -0.0, -2.5, 123456789.99, 1e-200, -1e200, Double.MinPositiveValue, Double.MaxValue).foreach { value =>
      val text = CoordinateFormat.padded(value)
      assertEquals(text.length, 12)
      assert(text.toDoubleOption.exists(_.isFinite), text)
    }
  }
  test("coordinates fit the display budget, including very small and large values") {
    List(-0.743643887037151, 0.13182590420533, 1.234567890123e-200, -1.23456789e200, Double.MinPositiveValue).foreach { value =>
      val text = CoordinateFormat.format(value, _.length <= 12)
      assert(text.length <= 12, text)
      assert(text.toDoubleOption.exists(_.isFinite), text)
    }
    assertEquals(CoordinateFormat.format(-2.5, _.length <= 12), "-2.5")
  }
  test("unchanged formatted coordinates preserve exact bounds even when their displays coincide") {
    val a = -0.743643887037151
    val b = Math.nextUp(a)
    val displayedA = CoordinateFormat.format(a, _.length <= 12)
    val displayedB = CoordinateFormat.format(b, _.length <= 12)
    assertEquals(displayedA, displayedB)
    assertEquals(CoordinateFormat.parse(displayedA, displayedA, a), Some(a))
    assertEquals(CoordinateFormat.parse(displayedB, displayedB, b), Some(b))
    assertEquals(CoordinateFormat.parse("-1.25", displayedA, a), Some(-1.25))
  }
  test("known Mandelbrot interior and escaping points") {
    List(Complex[Double](0, 0), Complex[Double](-1, 0)).foreach { p =>
      assertEquals(FractalMath.iterations(p, Fractal.Mandelbrot, 100), None)
    }
    assertEquals(FractalMath.iterations(Complex[Double](1, 0), Fractal.Mandelbrot, 100), Some(3))
    assertEquals(FractalMath.iterations(Complex[Double](2, 0), Fractal.Mandelbrot, 100), Some(2))
  }
  test("Julia with c=0 has unit disk as its filled set") {
    val julia = Fractal.Julia(Complex[Double](0, 0))
    assertEquals(FractalMath.iterations(Complex[Double](0.5, 0), julia, 100), None)
    assertEquals(FractalMath.iterations(Complex[Double](1, 0), julia, 100), None)
    assert(FractalMath.iterations(Complex[Double](1.1, 0), julia, 100).nonEmpty)
  }
  test("coordinate mapping reverses the screen y-axis") {
    assertEquals(Bounds.mandelbrot.at(0, 0), Complex[BigDecimal](BigDecimal("-2.5"), BigDecimal("1.5")))
    assertEquals(Bounds.mandelbrot.at(1, 1), Complex[BigDecimal](BigDecimal(1), BigDecimal("-1.5")))
  }
  test("Julia uses a safe escape radius for parameters outside the radius-two disk") {
    // z=2.5 is an exactly representable fixed point for c=-3.75.
    assertEquals(FractalMath.iterations(Complex[Double](2.5, 0), Fractal.Julia(Complex[Double](-3.75, 0)), 100), None)
  }
  test("parallel renderer produces an image with bounded and escaping pixels") {
    import cats.effect.unsafe.implicits.global
    val image = Renderer.render(Bounds(-2, 2, -2, 2), Fractal.Julia(Complex[BigDecimal](0, 0)), 100, 65, 65).unsafeRunSync()
    assertEquals(image.getWidth, 65)
    assertEquals(image.getHeight, 65)
    assertEquals(image.getRGB(32, 32), 0xff000000)
    assert(image.getRGB(0, 0) != 0xff000000)
  }
  test("zoom normalizes either drag direction") {
    val b = Bounds(-2, 2, -2, 2)
    assertEquals(b.zoom(0.25, 0.25, 0.75, 0.75), Bounds(-1, 1, -1, 1))
    assertEquals(b.zoom(0.75, 0.75, 0.25, 0.25), Bounds(-1, 1, -1, 1))
  }
  test("viewport fits without stretching and excludes letterbox margins") {
    val v = Viewport.fit(1000, 500, Bounds.julia)
    assertEquals(v, Viewport(250, 0, 500, 500))
    assert(!v.contains(249, 100))
    assertEquals(v.normalized(500, 250), (BigDecimal("0.5"), BigDecimal("0.5")))
  }
  test("zoom out doubles both spans around the current center") {
    val b = Bounds(-2.5, 1, -1.5, 1.5)
    val out = b.zoomOut
    assertEquals(out, Bounds(-4.25, 2.75, -3, 3))
    assertEquals(out.width, b.width * 2)
    assertEquals(out.height, b.height * 2)
    assertEquals(out.at(0.5, 0.5), b.at(0.5, 0.5))
  }
  test("panning preserves spans and moves the image with the pointer") {
    val b = Bounds(-2, 2, -1, 1)
    assertEquals(b.pan(0.25, 0.5), Bounds(-3, 1, 0, 2))
    assertEquals(b.pan(-0.25, -0.5), Bounds(-1, 3, -2, 0))
    assertEquals(b.pan(0, 0), b)
    val panned = b.pan(0.25, 0.5)
    assertEquals(panned.at(0.5, 0.75), b.at(0.25, 0.25))
  }
  test("bounds reject reversed ranges and decimal parsing rejects non-finite input") {
    assert(!Bounds(1, 1, -1, 1).valid)
    assert(!Bounds(2, 1, -1, 1).valid)
    assertEquals(CoordinateFormat.parse("NaN", "0", BigDecimal(0)), None)
    assertEquals(CoordinateFormat.parse("Infinity", "0", BigDecimal(0)), None)
    assert(Bounds(-BigDecimal("1e400"), BigDecimal("1e400"), -1, 1).valid)
  }
  test("Back restores bounds and iterations and stops after five changes") {
    val views = (0 to 6).map { n =>
      ViewSettings(Bounds(n, n + 4, -2, 2), 100 + n * 10)
    }
    val history = views.tail.foldLeft(ViewHistory(views.head))(_.moveTo(_))
    assertEquals(history.previous.size, 5)
    val restored = Iterator.iterate(history)(_.back).take(6).toList
    assertEquals(restored.map(_.current), views.reverse.take(6).toList)
    assertEquals(restored.last.back, restored.last)
    assertEquals(restored.last.previous, Nil)
  }
  test("unchanged settings do not consume history; a new view after Back saves the restored view") {
    val a = ViewSettings.default
    val b = ViewSettings(a.bounds.zoomOut, 200)
    val c = ViewSettings(a.bounds.pan(0.5, 0), 300)
    val history = ViewHistory(a).moveTo(b)
    assertEquals(history.moveTo(b), history)
    assertEquals(history.back.moveTo(c).previous, List(a))
    assertEquals(history.back.moveTo(c).back.current, a)
  }
  test("the supplied iteration count changes both Mandelbrot and Julia renders") {
    import cats.effect.unsafe.implicits.global
    val cases = List(
      (Bounds(0.5, 1.5, -0.5, 0.5), Fractal.Mandelbrot),
      (Bounds(-0.5, 0.5, -0.5, 0.5), Fractal.Julia(Complex[BigDecimal](1, 0)))
    )
    cases.foreach { (bounds, fractal) =>
      val low = Renderer.render(bounds, fractal, 2, 1, 1).unsafeRunSync()
      val high = Renderer.render(bounds, fractal, 3, 1, 1).unsafeRunSync()
      assertEquals(low.getRGB(0, 0), 0xff000000)
      assert(high.getRGB(0, 0) != 0xff000000)
    }
  }

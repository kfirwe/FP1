class Line(ps: Array[Point]) {

  // Linear regression (least squares) for points (x_i, y_i)
  // We follow: slope a = cov(x,y)/var(x), intercept b = ȳ - a * x̄
  // NOTE: 'a' is the slope and 'b' is the intercept to match the expected API.
  val a: Double = {
    val xs = ps.map(_.x)
    val ys = ps.map(_.y)
    val n = xs.length.toDouble
    val mx = xs.sum / n
    val my = ys.sum / n
    val num = xs.zip(ys).map { case (x, y) => (x - mx) * (y - my) }.sum / n
    val den = xs.map(x => {
      val dx = x - mx
      dx * dx
    }).sum / n
    if (den == 0.0) 0.0 else num / den
  }

  val b: Double = {
    val xs = ps.map(_.x)
    val ys = ps.map(_.y)
    val n = xs.length.toDouble
    val mx = xs.sum / n
    val my = ys.sum / n
    my - a * mx
  }

  // ŷ = a * x + b
  def f(x: Double): Double = a * x + b

  // Vertical distance |y - f(x)| (sufficient for our anomaly measure)
  def dist(p: Point): Double = math.abs(p.y - f(p.x))
}

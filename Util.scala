object Util {

  // Returns the maximum element in a non-empty list according to a comparator (x,y) => Int
  def max[A](xs: List[A], cmp: (A, A) => Int): A =
    xs.reduceLeft((acc, x) => if (cmp(acc, x) >= 0) acc else x)

  // Maps List[A] -> List[C] by composing f: A => B and g: B => C (pure & without mutation/loops)
  def map[A, B, C](as: List[A], f: A => B, g: B => C): List[C] =
    as.map(f andThen g)

  // Checks if a list is sorted according to the provided ordering predicate leq(x,y)
  def isSorted[A](as: List[A], leq: (A, A) => Boolean): Boolean =
    as.zip(as.drop(1)).forall { case (x, y) => leq(x, y) }

  // For each element in xs, returns the probability of seeing that element in xs
  def probs(xs: Array[Double]): Array[Double] = {
    val n = xs.length.toDouble
    val freq: Map[Double, Double] =
      xs.groupBy(identity).map { case (k, v) => k -> (v.length.toDouble / n) }
    xs.map(freq) // probability for each position, matching input order
  }

  // Shannon entropy (base 2) of the empirical distribution induced by xs
  def entropy(xs: Array[Double]): Double = {
    val n = xs.length.toDouble
    // count each distinct value once
    val counts = xs.groupBy(identity).values.map(_.length.toDouble)
    counts.foldLeft(0.0) { (acc, c) =>
      val p = c / n
      if (p == 0.0) acc else acc - p * (math.log(p) / math.log(2))
    }
  }

  // Mean (expected value) using population definition
  def mu(xs: Array[Double]): Double =
    xs.sum / xs.length

  // Population variance (divide by N)
  def variance(xs: Array[Double]): Double = {
    val m = mu(xs)
    xs.map(x => {
      val d = x - m
      d * d
    }).sum / xs.length
  }

  // z-score of value x w.r.t. the empirical distribution of xs
  def zscore(xs: Array[Double], x: Double): Double = {
    val sigma = math.sqrt(variance(xs))
    if (sigma == 0.0) 0.0 else (x - mu(xs)) / sigma
  }

  // Population covariance between xs and ys
  def cov(xs: Array[Double], ys: Array[Double]): Double = {
    require(xs.length == ys.length, "Arrays must have the same length")
    val n = xs.length.toDouble
    val mx = mu(xs)
    val my = mu(ys)
    (xs.zip(ys).map { case (x, y) => (x - mx) * (y - my) }.sum) / n
  }

  // Pearson correlation coefficient
  def pearson(xs: Array[Double], ys: Array[Double]): Double = {
    val sx = math.sqrt(variance(xs))
    val sy = math.sqrt(variance(ys))
    if (sx == 0.0 || sy == 0.0) 0.0 else cov(xs, ys) / (sx * sy)
  }
}

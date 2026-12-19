package de.dnpm.dip.similarity.core


/** Similarity network fusion (Wang et al. 2014), ported from the SNFtool R functions affinityMatrix and SNF
  * as used by PM4Onco (K = 20, t = 20, sigma = 0.5). Matrices are dense n×n, row-major. */
object Snf
{
  type M = Array[Array[Double]]

  val K = 20
  val T = 20
  val Sigma = 0.5
  /** Pool of best-ranked candidates (at least the result limit) fused with the index patient. */
  val PoolSize = 50
  private val eps = Math.ulp(1.0)

  /** Scaled exponential kernel on a distance matrix (SNFtool affinityMatrix). */
  def affinity(
    distance: M,
    k: Int,
    sigma: Double = Sigma
  ): M = {
    val n = distance.length
    val d = Array.tabulate(n,n)((i,j) => if (i == j) 0.0 else (distance(i)(j) + distance(j)(i)) / 2)
    // Mean distance to the k nearest neighbours, excluding the point itself (R: sorted[, 1:K+1] drops rank 1).
    val means = d.map(row => row.sorted.slice(1,k + 1).sum / math.min(k,n - 1) + eps)
    val w = Array.tabulate(n,n) { (i,j) =>
      val s = math.max((means(i) + means(j)) / 2 * 2 / 3 + d(i)(j) / 3 + eps,eps) * sigma
      math.exp(-d(i)(j) * d(i)(j) / (2 * s * s)) / (s * math.sqrt(2 * math.Pi))
    }
    Array.tabulate(n,n)((i,j) => (w(i)(j) + w(j)(i)) / 2)
  }

  private def normalize(x: M): M =
    x.map { row => val s = row.sum; row.map(_ / s) }

  private def symmetric(x: M): M =
    Array.tabulate(x.length,x.length)((i,j) => (x(i)(j) + x(j)(i)) / 2)

  /** Keeps each row's k largest entries and row-normalizes them (SNFtool .dominateset). */
  private def dominate(x: M,k: Int): M =
    x.map { row =>
      val cut = row.sorted(Ordering[Double].reverse)(math.min(k,row.length) - 1)
      val kept = row.map(v => if (v >= cut) v else 0.0)
      val s = kept.sum
      kept.map(_ / s)
    }

  private def times(a: M,b: M): M = {
    val n = a.length
    val bt = b.transpose
    Array.tabulate(n,n)((i,j) => { var s = 0.0; var l = 0; while (l < n) { s += a(i)(l) * bt(j)(l); l += 1 }; s })
  }

  /** Index row (member 0) without fusion: each network's row scaled to its largest off-diagonal entry, then the
    * weighted mean over networks. */
  def scaledRow(
    networks: Seq[M],
    weights: Seq[Double]
  ): Array[Double] = {
    val n = networks.head.length
    val rows = networks.map { w =>
      val top = (1 until n).map(w(0)(_)).max
      w(0).map(v => if (top > 0) v / top else 0.0)
    }
    Array.tabulate(n)(j => rows.zip(weights).map { case (r,wt) => r(j) * wt }.sum / weights.sum)
  }

  /** Fuses affinity networks over the same patients into one similarity network (SNFtool SNF). */
  def fuse(
    networks: Seq[M],
    k: Int,
    t: Int = T
  ): M =
    if (networks.size == 1)
      networks.head
    else {
      val n = networks.head.length
      var w = networks.map(x => symmetric(normalize(x))).toIndexedSeq
      val local = w.map(dominate(_,k))
      for (_ <- 1 to t) {
        w = w.indices.map { j =>
          val others = w.indices.filter(_ != j).map(w)
          val mean = Array.tabulate(n,n)((a,b) => others.map(_(a)(b)).sum / others.size)
          val next = times(times(local(j),mean),local(j).transpose)
          symmetric(Array.tabulate(n,n)((a,b) => next(a)(b) + (if (a == b) 1.0 else 0.0)))
        }
      }
      val avg = normalize(Array.tabulate(n,n)((a,b) => w.map(_(a)(b)).sum / w.size))
      Array.tabulate(n,n)((a,b) => (avg(a)(b) + avg(b)(a) + (if (a == b) 1.0 else 0.0)) / 2)
    }
}

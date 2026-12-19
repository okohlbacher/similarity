package de.dnpm.dip.similarity.core


import play.api.libs.json._


/** Selectable similarity measure (parameter "measure"), after the metrics compared by PM4Onco
  * (Manuilova et al. 2025, 2026): it changes set overlaps per criterion and the total, never the hit labels. */
object Measure extends Enumeration
{
  /** DIP default: graded per-criterion scores, weighted mean with missing criteria counted as 0. */
  val STANDARD,
  /** Set criteria as Jaccard |A∩B| / |A∪B| on graded overlap. */
  JACCARD,
  /** Set criteria as cosine (Ochiai) |A∩B| / sqrt(|A|·|B|) on graded overlap. */
  COSINE,
  /** Gower: set criteria as Jaccard, weighted mean over criteria assessable in both patients only. */
  GOWER,
  /** Graded per-criterion scores, total 1 − weighted Euclidean distance sqrt(Σw(1−s)² / Σw). */
  EUCLIDEAN,
  /** PM4Onco Gower–Chamfer: set criteria as symmetric nearest-neighbour mean, total as GOWER. */
  CHAMFER,
  /** PM4Onco similarity network fusion: graded per-criterion scores, total from fusing the per-criterion
    * networks of the index patient and the best-ranked candidates (Wang et al. 2014). */
  SNF,
  /** SNF's affinity kernel without fusion: each criterion's distance scaled by both patients' mean distance to
    * their nearest neighbours (hubness correction), criteria combined by their weights. */
  SCALED = Value

  val parameterId = "measure"

  def of(
    parameters: Map[String,JsValue]
  ): Value =
    parameters.get(parameterId)
      .flatMap(_.asOpt[String])
      .flatMap(id => values.find(_.toString == id))
      .getOrElse(STANDARD)

  /** Similarity of two weighted sets from their graded overlap o (0 ≤ o ≤ min(a,b)); None when a set is empty.
    * STANDARD keeps the caller's own coefficient. */
  def overlap(
    measure: Value,
    o: Double,
    a: Double,
    b: Double,
    standard: => Double
  ): Option[Double] =
    if (a <= 0 || b <= 0)
      None
    else
      Some(
        measure match {
          case JACCARD | GOWER => o / (a + b - o)
          case COSINE => o / math.sqrt(a * b)
          // ponytail: Chamfer over exact or 1:1-matched elements; graded criteria pass their own best matches.
          case CHAMFER => (o / a + o / b) / 2
          case _ => standard
        }
      )

  /** Whether the client may rerank a returned pool with the plain weighted sum. */
  def weightedSum(
    measure: Value
  ): Boolean =
    measure == STANDARD || measure == JACCARD || measure == COSINE
}

package de.dnpm.dip.similarity.core


final case class ThresholdLabeler
(
  thresholds: IndexedSeq[(String,Double)]
)
{
  require(thresholds.nonEmpty && thresholds.forall { case (_,threshold) => threshold.isFinite },"Invalid thresholds")
  require(
    thresholds.sliding(2)
      .forall { adjacentThresholds =>
        val values = adjacentThresholds.map { case (_,threshold) => threshold }
        values.size < 2 || values.head > values.last
      },
    "Thresholds must descend strictly"
  )
  def label(
    total: Double
  ): String =
    {
      val (label,_) = thresholds
        .find { case (_,threshold) => total >= threshold }
        .getOrElse(thresholds.last)
      label
    }
}

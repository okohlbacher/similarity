package de.dnpm.dip.similarity.core


class MtbTestProvider extends SimilarityMetricProvider[TestRecord]
{
  private val defaultMetricProperty = "dnpm.dip.similarity.mtb.metric.default"
  private val metricsProperty = "dnpm.dip.similarity.mtb.metrics"
  val useCase = "MTB"
  // Shared test resources must not add toy metrics to a downstream module's defaults.
  def metrics: Seq[SimilarityMetric[TestRecord]] =
    if (
      sys.props.get(defaultMetricProperty)
        .contains("weighted") || sys.props.get(metricsProperty).exists(_.contains("weighted"))
    )
      if (sys.props.get(metricsProperty).contains("weighted,total"))
        Seq(new TestKit.Weighted,new TestKit.Total)
      else
        Seq(new TestKit.Weighted)
    else
      Seq.empty
}

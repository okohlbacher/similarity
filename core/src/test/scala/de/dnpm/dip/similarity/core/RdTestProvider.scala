package de.dnpm.dip.similarity.core


class RdTestProvider extends SimilarityMetricProvider[String]
{
  private val defaultMetricProperty = "dnpm.dip.similarity.rd.metric.default"
  val useCase = "RD"
  def metrics: Seq[SimilarityMetric[String]] =
    if (
      !sys.props.get(defaultMetricProperty)
        .contains("rd-test")
    )
      Seq.empty
    else
      Seq(new Unprepared[String] {
        type Repr = String
        val descriptor: MetricDescriptor = TestKit.descriptor("rd-test",false)
          .copy(parameters =
            TestKit.descriptor("rd-test",false)
              .parameters.map(_.copy(enabledWhen = None))
          )
        def represent(
          record: String
        ): String =
          record
        def defaultPreset(
          query: String
        ): String =
          "score"
        def queryFeatures(
          query: String,
          request: MetricRequest
        ): QueryDescription =
          QueryDescription(
            Vector.empty,
            Nil,
            None
          )
        def score(
          cohort: Cohort[String],
          prepared: Unit,
          query: String,
          request: MetricRequest
        ): Either[SimilarityError,MetricResult] =
          Right(MetricResult(
            cohort.members.filter(request.eligible)
              .map(id => CandidateScore(id,"no",Vector.empty,Some(0),None)),
            Nil
          ))
      })
}

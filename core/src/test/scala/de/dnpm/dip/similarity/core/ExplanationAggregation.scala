package de.dnpm.dip.similarity.core


import play.api.libs.json._


class ExplanationAggregation extends AggregationStrategy
{
  val kind = "TEST_EXPLANATION"
  def checkDescriptor(
    d: MetricDescriptor
  ): List[String] =
    Nil
  def checkRequest(
    d: MetricDescriptor,
    v: Map[String,JsValue]
  ): List[String] =
    Nil
  def aggregate(
    d: MetricDescriptor,
    v: Map[String,JsValue],
    c: CandidateScore
  ): AggregatedRow = {
    val a = WeightedSum.aggregate(d,v,c)
    a.copy(S =
      c.modalities.map(_.explanation.matches.size)
        .sum.toDouble
    )
  }
  def pool(
    d: MetricDescriptor,
    v: Map[String,JsValue],
    rows: IndexedSeq[AggregatedRow]
  ): Option[(IndexedSeq[AggregatedRow],JsObject)] =
    None
}

package de.dnpm.dip.similarity.core


import play.api.libs.json._


class RelabelAggregation extends TestAggregation
{
  override val kind = "TEST_RELABEL"
  override def aggregate(
    d: MetricDescriptor,
    v: Map[String,JsValue],
    c: CandidateScore
  ): AggregatedRow = {
    val a = WeightedSum.aggregate(d,v,c)
    if (c.modalities.exists(_.explanation.matches.nonEmpty))
      a.copy(candidate = c.copy(label = "yes"))
    else
      a
  }
}

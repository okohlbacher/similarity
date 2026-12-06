package de.dnpm.dip.similarity.core


import play.api.libs.json._


class TestAggregation extends AggregationStrategy
{
  val kind = "TEST_SUM"
  def checkDescriptor(
    d: MetricDescriptor
  ): List[String] =
    WeightedSum.checkDescriptor(d)
  def checkRequest(
    d: MetricDescriptor,
    v: Map[String,JsValue]
  ): List[String] =
    WeightedSum
      .checkRequest(d,v)
  def aggregate(
    d: MetricDescriptor,
    v: Map[String,JsValue],
    c: CandidateScore
  ): AggregatedRow =
    WeightedSum
      .aggregate(d,v,c)
  def pool(
    d: MetricDescriptor,
    v: Map[String,JsValue],
    rows: IndexedSeq[AggregatedRow]
  ): Option[(IndexedSeq[AggregatedRow],JsObject)] =
    None
}

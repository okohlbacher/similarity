package de.dnpm.dip.similarity.core


import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._
import TestKit._


class MeasureTests extends AnyFlatSpec with Matchers
{
  private val d = descriptor("measure",true)
  private def total(
    measure: String
  ): Double = {
    val values =
      d.parameters.map(p => p.id -> p.default).toMap ++
        modalities.map(m => "w." + m.id -> JsNumber(1)) +
        (Measure.parameterId -> JsString(measure))
    val scores = Vector(Some(1.0),None,Some(0.5))
    WeightedSum.aggregate(
      d,
      values,
      CandidateScore(
        "p",
        "no",
        modalities.zip(scores).zipWithIndex.map { case ((m,s),i) => ModalityScore(m.id,s,s.isDefined,i,explanation) },
        None,
        None
      )
    ).S
  }

  "Measure totals" must "follow the weighted mean, Gower and Euclidean definitions" in {
    total("STANDARD") mustBe 0.5 +- 1e-9
    total("JACCARD") mustBe 0.5 +- 1e-9
    total("GOWER") mustBe 0.75 +- 1e-9
    total("EUCLIDEAN") mustBe (1 - math.sqrt(1.25 / 3)) +- 1e-9
    Measure.of(Map.empty) mustBe Measure.STANDARD
    Measure.weightedSum(Measure.GOWER) mustBe false
    Measure.weightedSum(Measure.COSINE) mustBe true
  }

  "Set overlap" must "give Jaccard, cosine and the caller's standard" in {
    Measure.overlap(Measure.JACCARD,1,2,3,-1).get mustBe 0.25 +- 1e-9
    Measure.overlap(Measure.GOWER,1,2,3,-1).get mustBe 0.25 +- 1e-9
    Measure.overlap(Measure.COSINE,1,2,3,-1).get mustBe (1 / math.sqrt(6)) +- 1e-9
    Measure.overlap(Measure.STANDARD,1,2,3,0.4).get mustBe 0.4
    Measure.overlap(Measure.JACCARD,0,0,3,0.4) mustBe None
  }
}

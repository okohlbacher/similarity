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
    total("CHAMFER") mustBe 0.75 +- 1e-9
    Measure.weightedSum(Measure.CHAMFER) mustBe false
    Measure.weightedSum(Measure.SNF) mustBe false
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
    Measure.overlap(Measure.CHAMFER,1,2,3,-1).get mustBe ((0.5 + 1.0 / 3) / 2) +- 1e-9
    Measure.overlap(Measure.SNF,1,2,3,0.4).get mustBe 0.4
  }

  // Reference values from a line-by-line numpy translation of SNFtool affinityMatrix and SNF (K = 3, t = 20).
  "SNF" must "reproduce SNFtool affinityMatrix and SNF" in {
    val d1 = Array(
      Array(0,.1,.2,.9,.8),Array(.1,0,.15,.85,.9),Array(.2,.15,0,.7,.95),Array(.9,.85,.7,0,.1),Array(.8,.9,.95,.1,0)
    ).map(_.map(_.toDouble))
    val d2 = Array(
      Array(0,.3,.1,.6,.9),Array(.3,0,.2,.8,.7),Array(.1,.2,0,.9,.6),Array(.6,.8,.9,0,.2),Array(.9,.7,.6,.2,0)
    ).map(_.map(_.toDouble))
    val w1 = Snf.affinity(d1,3)
    w1(0).zip(Seq(3.2640732033,2.2165290754,1.1084612684,0.0158911595,0.0338009344))
      .foreach { case (a,b) => a mustBe b +- 1e-8 }
    Snf.fuse(Seq(w1,Snf.affinity(d2,3)),3)(0).zip(Seq(0.8434728772,0.2925821116,0.2947730841,0.0382476451,0.0369093537))
      .foreach { case (a,b) => a mustBe b +- 1e-8 }
  }

  "SCALED" must "keep the single kernel and weight the criteria" in {
    val w1 = Array(Array(4.0,2.0,1.0),Array(2.0,4.0,1.0),Array(1.0,1.0,4.0))
    val w2 = Array(Array(4.0,1.0,3.0),Array(1.0,4.0,1.0),Array(3.0,1.0,4.0))
    Snf.scaledRow(Seq(w1),Seq(1.0)).toSeq.tail mustBe Seq(1.0,0.5)
    Snf.scaledRow(Seq(w1,w2),Seq(1.0,1.0)).toSeq.tail.zip(Seq(2.0 / 3,0.75)).foreach { case (a,b) => a mustBe b +- 1e-9 }
    Snf.scaledRow(Seq(w1,w2),Seq(3.0,1.0)).toSeq.tail.zip(Seq((3 + 1.0 / 3) / 4,(1.5 + 1) / 4)).foreach { case (a,b) => a mustBe b +- 1e-9 }
    Measure.weightedSum(Measure.SCALED) mustBe false
  }

  "SCALED with cohort scales" must "equal the pool computation when the pool is the whole cohort" in {
    val d1 = Array(
      Array(0,.1,.2,.9,.8),Array(.1,0,.15,.85,.9),Array(.2,.15,0,.7,.95),Array(.9,.85,.7,0,.1),Array(.8,.9,.95,.1,0)
    ).map(_.map(_.toDouble))
    val d2 = Array(
      Array(0,.3,.1,.6,.9),Array(.3,0,.2,.8,.7),Array(.1,.2,0,.9,.6),Array(.6,.8,.9,0,.2),Array(.9,.7,.6,.2,0)
    ).map(_.map(_.toDouble))
    val weights = Seq(3.0,1.0)
    val pool = Snf.scaledRow(Seq(Snf.affinity(d1,3),Snf.affinity(d2,3)),weights).drop(1)
    val expected = pool.map(_ / pool.max)
    def scale(d: Array[Array[Double]],i: Int) = Snf.neighbourMean(d(i).indices.filter(_ != i).map(d(i)(_)).toArray,3)
    val cohort = Snf.scaledTotals(
      Seq(d1(0).drop(1),d2(0).drop(1)),
      Seq(scale(d1,0),scale(d2,0)),
      Seq((1 to 4).map(scale(d1,_)).toArray,(1 to 4).map(scale(d2,_)).toArray),
      weights
    )
    cohort.zip(expected).foreach { case (a,b) => a mustBe b +- 1e-12 }
  }

  "ScaleStore" must "round-trip scales and stay off without its directory" in {
    val dir = java.nio.file.Files.createTempDirectory("scales")
    val scales = Map("a" -> Array(0.25,1.0),"b" -> Array(0.125,0.5))
    System.clearProperty(ScaleStore.property): Unit
    ScaleStore.save("x",scales)
    ScaleStore.load("x") mustBe None
    System.setProperty(ScaleStore.property,dir.toString)
    try {
      ScaleStore.load("x") mustBe None
      ScaleStore.save("x",scales)
      ScaleStore.load("x").get.view.mapValues(_.toSeq).toMap mustBe scales.view.mapValues(_.toSeq).toMap
    } finally { System.clearProperty(ScaleStore.property); () }
  }
}

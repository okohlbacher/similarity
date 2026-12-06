package de.dnpm.dip.similarity.mtb


import scala.collection.immutable.AbstractSeq
import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._

class FastPathTests extends AnyFlatSpec
{
  private val metric = new MTBSimilarityMetric(MTBResources.load())
  private val query = metric.represent(TestRecords.build("Q","C34.1",62,"female",Seq(("SNV","KRAS","G12C"))))
  private val values = Validation.complete(metric.descriptor,Nil,Some("GENE_PATHWAY"),Map.empty)

  "MTB scan" must "accept rows without reading explanation-only findings" in {
    val unreadable =
      new AbstractSeq[UnscoredFeature] with IndexedSeq[UnscoredFeature] {
        def length: Int =
          1
        def apply(
          i: Int
        ): UnscoredFeature =
          throw new AssertionError("scan built an explanation")
      }
    val cohort = Cohort(1L,Vector("P"),Vector(query.copy(unscored = unreadable)))
    val metricRequest = MetricRequest(values,Map.empty,50,"NONE",_ => true)
    val scan = metric.scan(cohort,(),query,metricRequest).toOption.get
    scan.table.size mustBe 1
    (scan.explain(Vector.empty).isEmpty) mustBe true
  }

  "MTB scan" must "reject filtered, ineligible and out-of-range explanation positions" in {
    val cohort = Cohort(1L,Vector("P","Q"),Vector(query.copy(entity = None),query))
    val metricRequest = MetricRequest(values,Map("ent" -> FeatureState.MUST),50,"NONE",_ == "P")
    val scan = metric.scan(cohort,(),query,metricRequest).toOption.get
    scan.table.size mustBe 0
    Vector(-1,0,1,2).foreach { position =>
      intercept[IllegalStateException](scan.explain(Vector(position)))
      intercept[IllegalStateException](metric.explain(cohort,(),query,metricRequest,Vector(position)))
    }
    (metric.explain(cohort,(),query,metricRequest,Vector.empty).toOption.get.isEmpty) mustBe true
  }
}

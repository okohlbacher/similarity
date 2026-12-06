package de.dnpm.dip.similarity.rd


import scala.util.Random
import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers


class NullTimingTests
extends AnyFlatSpec
with Matchers
{
  if (sys.props.contains("similarity.scale.nullTiming")) {
    "Phenotype scoring" must "measure scan and explanation on synthetic profiles" in {
      val resources = RDResources.load()
      val metric = new DipRDV0(resources)
      val hpo = resources.hpo
      val parents = hpo.terms.values.flatMap(_.parents).toSet
      val leaves = hpo.terms.keys.filterNot(parents).toVector.sorted
      val random = new Random(732L)
      def profile(size: Int): RDRepr = {
        val terms = hpo.leaves(random.shuffle(leaves).take(size))
        RDRepr(
          terms.map(id => Coded(id,hpo.terms(id).label)),
          Vector.empty,
          Vector.empty,
          None,
          None,
          Vector.empty
        )
      }
      val members = Vector.fill(2000)(profile(5 + random.nextInt(10)))
      val cohort = Cohort(1L,members.indices.map(_.toString).toVector,members)
      val request = TestData.request("DIAGNOSE_ME","RD-Q1").copy(eligible = _ => true)
      def timed[A](operation: => A): (A,Double) = {
        val start = System.nanoTime()
        val result = operation
        (result,(System.nanoTime() - start).toDouble / 1000000.0)
      }
      Vector(10,50,148).foreach { size =>
        val query = profile(size)
        query.leaves.size mustBe size
        metric.scan(cohort,metric.prepare(cohort),query,request).isRight mustBe true
        val prepared = metric.prepare(cohort)
        val (scan,scanMs) = timed(metric.scan(cohort,prepared,query,request))
        scan.isRight mustBe true
        val (warmScan,warmScanMs) = timed(metric.scan(cohort,prepared,query,request))
        warmScan.isRight mustBe true
        val coldPrepared = metric.prepare(cohort)
        val (coldExplanation,coldExplainMs) = timed(
          metric.explain(cohort,coldPrepared,query,request,Vector(0))
        )
        coldExplanation.isRight mustBe true
        val (explanation,explainMs) = timed(metric.explain(cohort,prepared,query,request,Vector(0)))
        explanation.isRight mustBe true
        coldExplanation mustBe explanation
        val (repeated,repeatMs) = timed(metric.explain(cohort,prepared,query,request,Vector(0)))
        repeated mustBe explanation
        info(
          f"leaves=$size coldScanMs=$scanMs%.3f warmScanMs=$warmScanMs%.3f coldExplainMs=$coldExplainMs%.3f warmExplainMs=$explainMs%.3f repeatExplainMs=$repeatMs%.3f"
        )
      }
    }
  }
}

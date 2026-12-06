package de.dnpm.dip.similarity.rd


import java.util.concurrent.{
  Callable,
  CountDownLatch,
  Executors,
  TimeUnit
}
import de.dnpm.dip.similarity.core._
import java.util.concurrent.atomic.AtomicInteger
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers


class PhenotypeRegressionTests
extends AnyFlatSpec
with Matchers
{
  "Phenotype scoring" must
    "reuse the prepared null buckets for repeated explanations and use their actual size" in {
      val metric = TestData.metric
      val cohort = TestData.cohort()
      val query = cohort.members(cohort.ids.indexOf("RD-Q1"))
      val request = TestData.request("DIAGNOSE_ME","RD-Q1").copy(eligible = _ => true)
      val prepared = metric.prepare(cohort)
      val leaves = query.leaves.map(_.code)
      val samples = Vector.fill(6)(Vector(0.0))
      prepared.nullDistribution(leaves,true)(samples) mustBe samples
      def explain(): CandidateScore =
        metric.explain(cohort,prepared,query,request,Vector(cohort.ids.indexOf("RD-P1"))).toOption.get.head
      val first = explain()
      val detail = first.modalities(1).explanation.extra.get.as[RDPhenotypeDetail]
      detail.negLog10p mustBe Some(-math.log10(0.5))
      explain() mustBe first
      (prepared.nullDistribution(leaves,true)(fail("Null distribution was drawn again")) eq
        samples) mustBe true
      val empty = metric
        .explain(cohort,RDCohortTerms(Vector.empty),query,request,Vector(cohort.ids.indexOf("RD-P1")))
        .toOption
        .get
        .head
        .modalities(1)
      val emptyDetail = empty.explanation.extra.get.as[RDPhenotypeDetail]
      emptyDetail.level mustBe PhenotypeLevel.NONE
      emptyDetail.negLog10p mustBe None
    }

  "Prepared phenotype nulls" must
    "distinguish every scoring input and retain recently read entries at the bound" in {
      val prepared = RDCohortTerms(Vector.empty)
      val draws = new AtomicInteger(0)
      def samples(): Vector[Vector[Double]] = {
        Vector(Vector(draws.incrementAndGet().toDouble))
      }
      val first = prepared.nullDistribution(Vector("A"),false)(samples())
      prepared.nullDistribution(Vector("A"),false)(samples()) mustBe first
      draws.get() mustBe 1
      prepared.nullDistribution(Vector("A"),true)(samples()) mustBe Vector(Vector(2.0))
      (1 to prepared.maxNullDistributions).foreach { index =>
        prepared.nullDistribution(Vector("A"),false)(fail("Recently read entry was evicted")) mustBe
          first
        prepared.nullDistribution(Vector(index.toString),false)(samples()).nonEmpty mustBe true
      }
      prepared.nullDistribution(Vector("A"),false)(fail("Recently read entry was evicted")) mustBe
        first
      prepared.nullDistributionEntries mustBe prepared.maxNullDistributions
      val before = draws.get()
      prepared.nullDistribution(Vector("A"),true)(samples()).nonEmpty mustBe true
      draws.get() must be > before
      prepared.nullDistributionEntries mustBe prepared.maxNullDistributions
      RDCohortTerms(Vector.empty).nullDistribution(Vector("A"),false)(samples()) must not be first
    }

  it must "compute different keys concurrently while allowing cached hits" in {
    val prepared = RDCohortTerms(Vector.empty)
    val samples = Vector(Vector(1.0))
    prepared.nullDistribution(Vector("cached"),false)(samples) mustBe samples
    val entered = new CountDownLatch(2)
    val release = new CountDownLatch(1)
    val executor = Executors.newFixedThreadPool(3)
    try {
      val requests = Vector("first","second").map { key =>
        executor.submit(
          new Callable[Vector[Vector[Double]]] {
            def call(): Vector[Vector[Double]] =
              prepared.nullDistribution(Vector(key),false) {
                entered.countDown()
                if (!release.await(10,TimeUnit.SECONDS))
                  throw new IllegalStateException("Computation was not released")
                samples
              }
          }
        )
      }
      // Deadlines guard a stuck test; both computations must enter before either is released.
      entered.await(10,TimeUnit.SECONDS) mustBe true
      val hit = executor.submit(
        new Callable[Vector[Vector[Double]]] {
          def call(): Vector[Vector[Double]] =
            prepared.nullDistribution(Vector("cached"),false)(fail("Cached entry was recomputed"))
        }
      )
      hit.get(10,TimeUnit.SECONDS) mustBe samples
      release.countDown()
      requests.foreach(_.get(10,TimeUnit.SECONDS) mustBe samples)
    } finally {
      release.countDown()
      executor.shutdownNow()
      ()
      executor.awaitTermination(10,TimeUnit.SECONDS) mustBe true
      ()
    }
  }
}

package de.dnpm.dip.similarity.itsupport


import java.util.Locale

import de.dnpm.dip.similarity.core._
import de.dnpm.dip.similarity.mtb.MTBAdapter
import de.dnpm.dip.similarity.rd.RDAdapter
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import play.api.libs.json._


class ToyLoadingTests
extends AnyFlatSpec
{
  import ToyTestData._


  private def check[R: Reads: Writes,E](
    adapter: UseCaseAdapter[R,E],
    records: IndexedSeq[R],
    genes: R => Set[String],
    fixtures: () => IndexedSeq[R]
  ): Unit = {
    val uc      = adapter.useCase.toLowerCase(Locale.ROOT)
    val default = s"dip-$uc-v0"
    val ids     = Vector(default,"toy-gene-jaccard","toy-opaque-topk")
    def selected[A](
      metrics: Seq[String]
    )(
      run: => A
    ): A = {
      val key      = s"dnpm.dip.similarity.$uc.metrics"
      val previous = sys.props.get(key)
      val defaultKey = s"dnpm.dip.similarity.$uc.metric.default"
      val previousDefault = sys.props.get(defaultKey)
      try {
        (sys.props.put(key,metrics.mkString(","))): Unit
        (sys.props.put(defaultKey,default)): Unit
        run
      } finally {
        previous match {
          case Some(value) => (sys.props.put(key,value)): Unit
          case None        => (sys.props.remove(key)): Unit
        }
        previousDefault match {
          case Some(value) => (sys.props.put(defaultKey,value)): Unit
          case None        => (sys.props.remove(defaultKey)): Unit
        }
      }
    }
    "ToyLoading" must s"$uc: ServiceLoader offers configured metrics in config order, views and searches work" in {
      selected(ids) {
        val engine = SimilarityEngine.load(adapter)
        engine.config.metrics.map(_.id) mustBe (ids)
        engine.config.defaultMetric mustBe (default)
        val svc = bind(engine,records.take(12))
        ids.foreach { id =>
          val view = svc.indexPatient(adapter.patientId(records.head),Some(id),"test").toOption.get
          view.metric mustBe (id)
          val req = request(adapter.useCase,view.patientId,id)
            .copy(preset = Some(view.defaultPreset),minLabel = None)
          (svc.search(req,"test").isRight) mustBe true
        }
        selected(Vector(default)) {
          val engine = SimilarityEngine.load(adapter)
          engine.config.metrics.map(_.id) mustBe (Vector(default))
          engine.config.defaultMetric mustBe (default)
        }
      }
    }
    "ToyLoading" must s"$uc: toy searches preserve tie order, labels and the empty-gene note" in {
      selected(ids) {
        // Reusing a generated record with new ids supplies known positive score ties.
        val generated = fixtures()
        val q         = generated.head
        (genes(q).nonEmpty && generated.exists(r => genes(r).isEmpty)) mustBe true
        val cohort =
          Vector(withId(q,s"$uc-Q"),withId(q,s"000-$uc-A"),withId(q,s"000-$uc-B")) ++ generated.take(12)
        val svc = bind(SimilarityEngine.load(adapter),cohort)
        ids.tail.foreach { id =>
          val req       = request(adapter.useCase,s"$uc-Q",id)
          val result    = svc.search(req,"test").toOption.get
          val explained = MetricLaws.explainedRows(svc,req,result)
          result.results.take(2).map(_.patientId) mustBe (Vector(s"000-$uc-A",s"000-$uc-B"))
          if (id == "toy-gene-jaccard") {
            result.results.map(_.label).toSet mustBe (Set("GOOD","SOME","NONE"))
            val emptyIds = cohort.filter(r => genes(r).isEmpty).map(adapter.patientId).toSet
            (explained.exists { row =>
              emptyIds(row.patientId) && row.label == "NONE" && row.modalities.head.s.contains(0.0) &&
              row.modalities.head.explanation.notes.exists(_.code == "NO_CANDIDATE_DATA")
            }) mustBe true
          }
        }
      }
    }
  }


  check(new MTBAdapter,mtb,GeneSets.mtb,() => mtbFixtures)
  check(new RDAdapter,rd,GeneSets.rd,() => rd)
}

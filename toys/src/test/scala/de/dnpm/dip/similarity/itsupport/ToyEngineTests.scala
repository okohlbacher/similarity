package de.dnpm.dip.similarity.itsupport


import java.util.concurrent.CyclicBarrier
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit
import org.scalatest.Assertion
import scala.util.Random

import de.dnpm.dip.similarity.core._
import de.dnpm.dip.similarity.mtb.MTBAdapter
import de.dnpm.dip.similarity.rd.RDAdapter
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import play.api.libs.json._
import scala.concurrent.{
  Await,
  ExecutionContext,
  Future
}
import scala.concurrent.duration._
import java.util.concurrent.atomic.AtomicInteger


class ToyEngineTests
extends AnyFlatSpec
{
  import ToyTestData._


  private def check[R,E](
    adapter: UseCaseAdapter[R,E],
    records: IndexedSeq[R],
    genes: R => Set[String]
  ): Unit = {
    Seq[SimilarityMetric[R]](new ToyGeneJaccard(genes),new ToyOpaqueTopK(genes)).foreach { metric =>
      val d = metric.descriptor
      "ToyEngine" must s"${adapter.useCase}/${d.id}: MetricLaws on 200 diversified generated records including an empty query" in {
        records.size mustBe (200)
        (records
          .sortBy(adapter.patientId)(Scoring.codePointOrdering)
          .take(5)
          .exists(r => genes(r).isEmpty)) mustBe true
        records.count(r => genes(r).isEmpty) mustBe (20)
        (records.forall(r => genes(r).size <= 6)) mustBe true
        (records.flatMap(genes).toSet.size >= 40) mustBe true
        MetricLaws.check(adapter,metric,records,14L) mustBe (Nil)
      }
      "ToyEngine" must s"${adapter.useCase}/${d.id}: engine SCORE order, limit, minLabel, counts and deterministic JSON" in {
        val svc    = service(adapter,Seq(metric),records)
        val req    = request(adapter.useCase,adapter.patientId(records.head),d.id)
        val result = svc.search(req,"test").toOption.get
        val sorted = result.results.sortBy(r => (-Scoring.scoreKey(r.S),r.patientId))(
          Ordering.Tuple2(Ordering.Long,Scoring.codePointOrdering)
        )
        result.results mustBe (sorted)
        (result.results.forall(_.patientId != req.indexPatientId)) mustBe true
        (result.counts.checked == 199 && result.counts.returned == result.results.size) mustBe true
        (result.pool.isEmpty && result.results.forall(_.C.isEmpty)) mustBe true
        val eligible = records.tail.filter(r =>
          adapter.admits(adapter.entry(r),adapter.entry(records.head),result.request.parameters)
        )
        if (d.exhaustive) {
          (result.counts.eligible.contains(eligible.size)) mustBe true
          val labels = result.results.groupBy(_.label).view.mapValues(_.size).toMap
          labels.keySet mustBe (Set("GOOD","SOME","NONE"))
          (result.counts.byLabel.get.forall {
            case (label,n) => n == labels.getOrElse(label,0)
          }) mustBe true
          (result.overview.get \ "hits").as[Int] mustBe (result.results.count(r =>
            d.labels.find(_.id == r.label).get.rank >= d.hitMinRank
          ))
        } else {
          val byId   = records.map(r => adapter.patientId(r) -> genes(r)).toMap
          val shared = eligible
            .filter(r => genes(r).intersect(genes(records.head)).nonEmpty)
            .map(adapter.patientId)
            .toSet
          (result.results.nonEmpty && result.results.forall(r =>
            byId(r.patientId).intersect(genes(records.head)).nonEmpty
          )) mustBe true
          result.results.map(_.patientId).toSet mustBe (shared)
          (result.counts.returned < eligible.size) mustBe true
          val json = Json.toJson(result)
          (json \ "counts" \ "eligible").get mustBe (JsNull)
          (json \ "counts" \ "byLabel").get mustBe (JsNull)
          ((json \ "overview").get == JsNull && (json \ "pool").get == JsNull) mustBe true
        }
        val small = svc.search(req.copy(limit = Some(3)),"test").toOption.get
        small.results.map(_.patientId) mustBe (result.results.take(3).map(_.patientId))
        val minLabel = if (d.exhaustive) "SOME" else "TOP"
        val filtered = svc.search(req.copy(minLabel = Some(minLabel)),"test").toOption.get
        filtered.results mustBe (result.results.filter(_.label != "NONE").zipWithIndex.map {
          case (r,i) => r.copy(rank = i + 1)
        })
        if (d.exhaustive) {
          result.counts.returned - filtered.counts.returned mustBe (result.results.count(_.label == "NONE"))
          filtered.results.map(_.label).toSet mustBe (Set("GOOD","SOME"))
          filtered.counts.eligible mustBe result.counts.eligible
          filtered.counts.byLabel mustBe result.counts.byLabel
        }
        val shuffled = service(adapter,Seq(metric),new Random(42L).shuffle(records))
        Json.stringify(Json.toJson(result)) mustBe (Json.stringify(
          Json.toJson(shuffled.search(req,"test").toOption.get)
        ))
        if (adapter.useCase == "RD") {
          Vector(true,false).foreach { solved =>
            val params   = Map("pools.solved" -> JsBoolean(solved),"pools.unsolved" -> JsBoolean(!solved))
            val selected = svc.search(req.copy(parameters = params),"test").toOption.get
            val admitted = records.tail
              .filter(r =>
                adapter.admits(adapter.entry(r),adapter.entry(records.head),selected.request.parameters)
              )
              .map(adapter.patientId)
              .toSet
            (admitted.nonEmpty && admitted.size < records.size - 1) mustBe true
            (selected.results.forall(r => admitted(r.patientId))) mustBe true
            if (d.exhaustive) (selected.counts.eligible.contains(admitted.size)) mustBe true
          }
        }
      }
      "ToyEngine" must s"${adapter.useCase}/${d.id}: validation precedes readiness and missing patient" in {
        val engine   = new SimilarityEngine(adapter,Seq(metric),d.id,Limits())
        val notReady = engine.bind(new CohortSource[EngineEntry[E]] {
          def snapshot: Option[(Long,IndexedSeq[EngineEntry[E]])] =
            None
        })
        val req = request(adapter.useCase,"missing",d.id)
        def invalid(
          r: SearchRequest
        ): Assertion = {
          (notReady
            .search(r,"test")
            .left
            .toOption
            .exists(_.isInstanceOf[SimilarityError.Invalid])) mustBe true
          (service(adapter,Seq(metric),records)
            .search(r,"test")
            .left
            .toOption
            .exists(_.isInstanceOf[SimilarityError.Invalid])) mustBe true
        }
        (notReady
          .search(req.copy(contract = "v0",metric = Some("unknown")),"test")
          .left
          .toOption
          .exists(_.isInstanceOf[SimilarityError.Incompatible])) mustBe true
        val ordered = req.copy(
          metric = Some("bad-metric"),
          preset = Some("bad-preset"),
          parameters = Map("bad-parameter" -> JsBoolean(true))
        )
        val firstError =
          notReady.search(ordered,"test").left.toOption.get.asInstanceOf[SimilarityError.Invalid]
        (firstError.messages.head.contains("bad-metric")) mustBe true
        val presetError = notReady
          .search(ordered.copy(metric = Some(d.id)),"test")
          .left
          .toOption
          .get
          .asInstanceOf[SimilarityError.Invalid]
        (presetError.messages.head.contains("bad-preset")) mustBe true
        invalid(req.copy(metric = Some("unknown"),preset = Some("unknown")))
        invalid(req.copy(preset = Some("unknown"),parameters = Map("unknown" -> JsBoolean(true))))
        invalid(req.copy(parameters = Map("unknown" -> JsBoolean(true))))
        invalid(req.copy(minLabel = Some("unknown")))
        invalid(req.copy(limit = Some(0)))
        if (d.exhaustive) {
          Vector[JsValue](JsNumber(0.49),JsNumber(2.01),JsString("NaN"),JsNull).foreach { v =>
            invalid(req.copy(parameters = Map("jaccard.exponent" -> v)))
          }
          notReady.search(
            req.copy(parameters = Map("jaccard.exponent" -> JsNumber(1.3))),
            "test"
          ) mustBe (Left(SimilarityError.NotReady))
        }
        notReady.search(req,"test") mustBe (Left(SimilarityError.NotReady))
        (service(adapter,Seq(metric),records)
          .search(req,"test")
          .left
          .toOption
          .exists(_.isInstanceOf[SimilarityError.NotFound])) mustBe true
      }
    }
    "ToyEngine" must s"${adapter.useCase}/opaque: prepare single-flight once per version under concurrent searches" in {
      val calls  = new AtomicInteger(0)
      val metric = new ToyOpaqueTopK[R](genes) {
        override def prepare(
          c: Cohort[Repr]
        ): Prepared = {
          (calls.incrementAndGet()): Unit; super.prepare(c)
        }
      }
      val engine  = new SimilarityEngine(adapter,Seq(metric),metric.descriptor.id,Limits())
      val entries = records.map(engine.entry).sortBy(_.patientId)(Scoring.codePointOrdering)
      @volatile var version = 1L
      val svc = engine.bind(new CohortSource[EngineEntry[E]] {
        def snapshot: Option[(Long,IndexedSeq[EngineEntry[E]])] =
          Some(version -> entries)
      })
      val executor                      = Executors.newFixedThreadPool(16)
      implicit val ec: ExecutionContext = ExecutionContext.fromExecutor(executor)
      try {
        def searches(): Assertion = {
          val barrier = new CyclicBarrier(16)
          val results = Await.result(
            Future.sequence(
              Vector.tabulate(16)(i =>
                Future {
                  (barrier.await(10,TimeUnit.SECONDS)): Unit
                  svc.search(
                    request(adapter.useCase,adapter.patientId(records(i)),metric.descriptor.id),
                    "test"
                  )
                }
              )
            ),
            30.seconds
          )
          (results.forall(_.isRight)) mustBe true
        }
        searches(); calls.get mustBe (1)
        version = 2L
        searches(); calls.get mustBe (2)
        searches(); calls.get mustBe (2)
      } finally executor.shutdown()
    }
  }


  check(new MTBAdapter,mtb,GeneSets.mtb)
  check(new RDAdapter,rd,GeneSets.rd)
}

package de.dnpm.dip.similarity.core


import java.util.concurrent.atomic.{
  AtomicBoolean,
  AtomicInteger,
  AtomicReference
}
import java.util.concurrent.TimeUnit
import java.util.concurrent.Executors
import java.util.concurrent.CyclicBarrier
import java.util.concurrent.CountDownLatch
import java.util.concurrent.ConcurrentLinkedQueue
import java.lang.Math.nextUp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._
import scala.collection.immutable.ListMap
import scala.concurrent.{
  Await,
  ExecutionContext,
  Future
}
import scala.concurrent.duration._
import TestKit._


class EngineTests extends AnyFlatSpec with Matchers
{
  "Engine" must "reject aggregation that relabels candidates from explanations" in {
    val d = descriptor("custom",true)
    val m =
      new Weighted(d.copy(aggregation = d.aggregation.copy(kind = "TEST_RELABEL"))) {
        override def score(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,MetricResult] =
          super.score(c,p,q,r)
            .map(x =>
              x.copy(candidates =
                x.candidates.map(c =>
                  c.copy(modalities =
                    c.modalities.map(m =>
                      m.copy(explanation =
                        explanation.copy(matches = Vector(Match(None,None,None,Some(1.0),true,None)))
                      )
                    )
                  )
                )
              )
            )
      }
    val r = request("custom")
      .copy(minLabel = Some("yes"))
    for (explain <- Vector(false,true)) {
      val e = engine(m)
      val s = e.bind(new Source(e))
      (0 until 2)
        .foreach { _ =>
          val error = intercept[IllegalStateException] {
            if (explain)
                s.explain(ExplanationRequest.of(r,Map.empty,"a"),"")
              else
                s.search(r,"")
          }
          (error.getMessage.endsWith("explained aggregate changes its candidate")) mustBe true
        }
    }
  }
  "Engine" must "verify eligibility once per miss and skip it on hits" in {
    val admissionCalls = new AtomicInteger(0)
    val adapter =
      new Adapter {
        override def admits(
          c: TestRecord,
          q: TestRecord,
          v: Map[String,JsValue]
        ): Boolean = {
          admissionCalls.incrementAndGet()
          super.admits(c,q,v)
        }
      }
    // The scan uses eligibility, but both explainers reuse their scored candidates.
    val m =
      new Weighted {
        val scored = new AtomicReference(Vector.empty[CandidateScore]: IndexedSeq[CandidateScore])
        override def scan(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,Scan] =
          super.scan(c,p,q,r)
            .map { s =>
              scored.set(s.explain(s.table.positionsInOrder))
              s
            }
        override def explain(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest,
          ps: IndexedSeq[Int]
        ): Either[SimilarityError,IndexedSeq[CandidateScore]] =
          Right(
            ps.map(pos =>
              scored.get().find(_.patientId == c.ids(pos))
                .get
            )
          )
      }
    val e = new SimilarityEngine(adapter,Seq(m),m.descriptor.id,Limits())
    val s = e.bind(new Source(e))
    (s.search(request(),"")
      .isRight) mustBe true
    admissionCalls.get() mustBe 2 * (records.size - 1)
    admissionCalls.set(0)
    (s.search(request(),"")
      .isRight) mustBe true
    (s.explain(ExplanationRequest.of(request(),Map.empty,"a"),"")
      .isRight) mustBe true
    admissionCalls.get() mustBe 0
    (s.explain(
      ExplanationRequest.of(
        request()
          .copy(parameters = Map("integer" -> JsNumber(6))),
        Map.empty,
        "a"
      ),
      ""
    )
      .isRight) mustBe true
    admissionCalls.get() mustBe 2 * (records.size - 1)
  }
  "Engine" must "fail cyclic scan and explain calls within one second" in {
    implicit val ec: ExecutionContext = ExecutionContext.global
    val cycle =
      new Weighted {
        override def score(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,MetricResult] =
          scan(c,p,q,r)
            .map(_ => MetricResult(Vector.empty,Nil))
      }
    val brokenExplain =
      new Weighted {
        override def scan(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,Scan] =
          super.scan(c,p,q,r)
            .map(s => new Scan(s.table,s.warnings,_ => throw new StackOverflowError))
        override def explain(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest,
          ps: IndexedSeq[Int]
        ): Either[SimilarityError,IndexedSeq[CandidateScore]] =
          throw new StackOverflowError
      }
    for (m <- Vector(cycle,brokenExplain)) {
      val e = engine(m)
      val s = e.bind(new Source(e))
      for (explain <- Vector(false,true); _ <- 0 until 2) {
        val f = Future {
          if (explain)
            s.explain(ExplanationRequest.of(request(),Map.empty,"a"),"")
          else
            s.search(request(),"")
        }
        val error = intercept[IllegalStateException] { Await.result(f,1.second) }
        error.getMessage mustBe s"${m.descriptor.id}: score, scan and explain call each other"
      }
    }
  }
  private def run(
    r: SearchRequest = request(),
    ms: Seq[SimilarityMetric[TestRecord]] = Seq(new Weighted)
  ): SearchResult = {
    val e = engine(ms: _*)
    e.bind(new Source(e))
      .search(r,"user")
      .toOption
      .get
  }
  "Engine" must "track table counts, bytes and recency and support disabled caching" in {
    TestKit.withCache(Some("2")) {
      val m = new Probe
      val e = engine(m)
      val service = e.bind(new Source(e))
      def search(
        n: Int
      ): Unit = {
        (service.search(
            request()
              .copy(parameters = Map("integer" -> JsNumber(n))),
            ""
          )
            .isRight) mustBe true
        ()
      }
      search(1); search(2)
      val c = Cohort(1L,records.map(_.id),records)
      val mr = MetricRequest(Map.empty,Map.empty,1,"no",_ != "q")
      val bytes =
        ScoreTable.from(
          m.descriptor,
          c,
          m.score(c,(),records.head,mr)
            .toOption
            .get
        )
          .bytes
      (e.cacheEntries == 2 && e.cachedBytes == 2L * bytes) mustBe true
      search(1); search(3)
      (m.scans == 3 && e.cacheEntries == 2) mustBe true
      search(1)
      m.scans mustBe 3
      search(2)
      (m.scans == 4 && e.cachedBytes == 2L * bytes) mustBe true
    }
    TestKit.withCache(Some("0")) {
      val m = new Probe
      val e = engine(m)
      val service = e.bind(new Source(e))
      (0 until 2)
        .foreach(_ =>
          (service.search(request(),"")
            .isRight) mustBe true
        )
      (e.cacheEntries == 0 && e.cachedBytes == 0L && m.scans == 2) mustBe true
    }
  }
  "Engine" must "sum cached bytes across tables of different sizes" in {
    TestKit.withCache(Some("2")) {
      val m = new TopK
      val e = engine(m)
      val service = e.bind(new Source(e))
      val c = Cohort(1L,records.map(_.id),records)
      val prepared = m.prepare(c)
      val bytes = Vector(1,2)
        .map { n =>
          val r = MetricRequest(Map.empty,Map.empty,n,"no",_ != "q")
          (service.search(
            request("top")
              .copy(limit = Some(n)),
            ""
          )
            .isRight) mustBe true
          ScoreTable.from(
            m.descriptor,
            c,
            m.score(c,prepared,records.head,r)
              .toOption
              .get
          )
            .bytes
        }
      (bytes.distinct
        .size == 2 && e.cacheEntries == 2 && e.cachedBytes == bytes.sum) mustBe true
    }
  }
  "Engine" must "keep failed scans out of the cache" in {
    val m =
      new Probe {
        override def scan(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,Scan] = {
          scans += 1
          Left(SimilarityError.Invalid(List("test")))
        }
      }
    val e = engine(m)
    val service = e.bind(new Source(e))
    (0 until 2)
      .foreach(_ =>
        (service.search(request(),"")
          .isLeft) mustBe true
      )
    (m.scans == 2 && e.cacheEntries == 0 && e.cachedBytes == 0L) mustBe true
  }
  "Engine" must "explain the distinct sorted union of returned and pool positions once per search" in {
    val m = new Probe
    val e = engine(m)
    val service = e.bind(new Source(e))
    (0 until 3)
      .foreach { _ =>
        val result =
          service.search(
            request()
              .copy(limit = Some(1)),
            ""
          )
            .toOption
            .get
        val ids =
          (result.results ++ result.pool.toIndexedSeq
            .flatMap(_.entries))
            .map(_.patientId)
            .distinct
        val orderedIds = records.map(_.id)
          .sorted(Scoring.codePointOrdering)
        m.explained.last mustBe ids.map(orderedIds.indexOf)
          .sorted
      }
    (m.explained.size == 3 && m.scans == 1 && m.scores == 3) mustBe true
  }
  "Engine" must "call a reference-only metric once per cache hit" in {
    val calls = new AtomicInteger(0)
    val m =
      new Weighted {
        override def score(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,MetricResult] = {
          calls.incrementAndGet()
          super.score(c,p,q,r)
        }
      }
    val e = engine(m)
    val service = e.bind(new Source(e))
    (1 to 3)
      .foreach { expected =>
        (service.search(request(),"")
          .isRight) mustBe true
        (calls.get() == expected && e.cacheEntries == 1) mustBe true
      }
  }
  "Engine" must "skip explanations when no rows are emitted" in {
    val m =
      new Probe {
        override def score(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,MetricResult] =
          super.score(c,p,q,r)
            .map(_.copy(candidates = Vector.empty))
      }
    val e = engine(m)
    val service = e.bind(new Source(e))
    (0 until 2)
      .foreach(_ =>
        (service.search(request(),"")
          .toOption
          .get.results.isEmpty) mustBe true
      )
    (m.explained.isEmpty && m.scores == 1) mustBe true
  }
  "Engine" must
    "reject changed scores, labels, presence, modalities, positions and row counts on misses and hits" in {
      val changes = Vector[IndexedSeq[CandidateScore] => IndexedSeq[CandidateScore]](
        _.map(c => c.copy(modalities = c.modalities.map(m => m.copy(s = m.s.map(nextUp))))),
        _.map(c =>
          c.copy(label =
            if (c.label == "yes")
              "no"
            else
              "yes"
          )
        ),
        _.drop(1),
        rows => rows :+ rows.head,
        _.map(c => c.copy(patientId = "q")),
        _.map(c => c.copy(modalities = c.modalities.reverse)),
        _.map(c => c.copy(modalities = c.modalities.map(_.copy(s = None)))),
        _.map(c => c.copy(modalities = c.modalities.map(m => m.copy(assessable = !m.assessable)))),
        _.map(_.copy(total = Some(0.0)))
      )
      changes.foreach { transform =>
        val corrupt = new AtomicBoolean(false)
        val m =
          new Probe {
            override def change(
              rows: IndexedSeq[CandidateScore]
            ): IndexedSeq[CandidateScore] =
              if (corrupt.get())
                transform(rows)
              else
                rows
          }
        val e = engine(m)
        val service = e.bind(new Source(e))
        (service.search(request(),"")
          .isRight) mustBe true
        corrupt.set(true)
        intercept[IllegalStateException] { service.search(request(),"") }
        intercept[IllegalStateException] {
          service.search(
            request()
              .copy(limit = Some(1)),
            ""
          )
        }
      }
    }
  "Engine" must "reject tables for another cohort version or size" in {
    Vector(true,false)
      .foreach { wrongVersion =>
        val m =
          new Probe {
            override def scan(
              c: Cohort[TestRecord],
              p: Unit,
              q: TestRecord,
              r: MetricRequest
            ): Either[SimilarityError,Scan] =
              score(c,p,q,r)
                .map { result =>
                  val other =
                    if (wrongVersion)
                      c.copy(version = c.version + 1L)
                    else
                      c.copy(ids = c.ids :+ "extra",members = c.members :+ q)
                  Scan.of(descriptor,other,result)
                }
          }
        val e = engine(m)
        intercept[IllegalStateException] {
          e.bind(new Source(e))
            .search(request(),"")
        }
        e.cacheEntries mustBe 0
      }
  }
  "Engine" must "reject aggregation based on explanation matches" in {
    val d = descriptor("custom",true)
    val m =
      new Weighted(d.copy(aggregation = d.aggregation.copy(kind = "TEST_EXPLANATION"))) {
        override def score(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,MetricResult] =
          super.score(c,p,q,r)
            .map(result =>
              result.copy(candidates =
                result.candidates.map(c =>
                  c.copy(modalities =
                    c.modalities.map(m =>
                      m.copy(explanation =
                        explanation.copy(matches = Vector(Match(None,None,None,Some(1.0),true,None)))
                      )
                    )
                  )
                )
              )
            )
      }
    val e = engine(m)
    val error = intercept[IllegalStateException] {
      e.bind(new Source(e))
        .search(request("custom"),"")
    }
    (error.getMessage.contains("aggregate")) mustBe true
  }
  "Engine" must "report a score to scan call cycle" in {
    val m =
      new Weighted {
        override def score(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,MetricResult] =
          scan(c,p,q,r)
            .map(_ => MetricResult(Vector.empty,Nil))
      }
    (MetricLaws.check(new Adapter,m,records,7L)
      .exists(_.contains("score, scan and explain call each other"))) mustBe true
  }
  "Engine" must "sort by label rank, rounded score and code-point identifier ties" in {
    val result = run()
    result.results.map(_.patientId) mustBe Vector("a","b","c")
    result.results.map(_.rank) mustBe Vector(1,2,3)
    val d = descriptor("x",true)
    def a(
      id: String,
      label: String,
      s: Double
    ) =
      AggregatedRow(
        CandidateScore(id,label,Vector.empty,None,None),
        s,
        None,
        Vector.empty
      )
    val rows = Vector(a("z","no",1),a("\uD800\uDC00","yes",0.2),a("\uE000","yes",0.2000000001))
    Scoring.sort(d,rows,SortMode.SCORE)
      .head
      .candidate.patientId mustBe "z"
    Scoring.sort(d,rows,SortMode.LABEL)
      .map(_.candidate.patientId) mustBe
      Vector("\uE000","\uD800\uDC00","z")
    Scoring.scoreKey(0.0000000005) mustBe 1L
  }
  "Scoring.sort" must "order equal S by the tie key (standard total) before the patient id" in {
    val d = descriptor("x",true)
    def row(id: String, s: Double, tie: Double) =
      AggregatedRow(CandidateScore(id,"no",Vector.empty,None,None),s,None,Vector.empty,tie)
    val rows = Vector(row("a",1.0,0.2),row("b",1.0,0.9),row("c",0.5,1.0),row("d",1.0,0.9))
    Scoring.sort(d,rows,SortMode.SCORE).map(_.candidate.patientId) mustBe Vector("b","d","a","c")
  }
  "Engine" must "preserve counts, thresholds, views, resources, query flags and warnings" in {
    val r = run(request()
      .copy(minLabel = Some("yes"),limit = Some(1)))
    r.counts mustBe Counts(3,Some(3),1,Some(ListMap("yes" -> 2,"no" -> 1)))
    (r.overview.get \ "hits")
      .as[Int] mustBe 2
    r.resources mustBe Map("test" -> "1")
    r.results.head
      .summary mustBe new Adapter()
      .summary(records(1))
    r.queryAssessable mustBe Map("one" -> true,"two" -> true,"three" -> true)
    r.warnings.map(_.code) mustBe Vector("A","Q")
    (r.warnings.last
      .text == "Hinweis" && r.warnings.last
      .items == List("A","B")) mustBe true
    r.pool.get
      .outsideByLabel("no") mustBe 1
  }
  "Engine" must "retain pool labels and assign independent contiguous result ranks" in {
    val base = descriptor("weighted",true)
    val m =
      new Weighted(base.copy(aggregation = base.aggregation.copy(poolListSize = Some(10)))) {
        override def score(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,MetricResult] =
          super.score(c,p,q,r)
            .map(x =>
              x.copy(candidates =
                x.candidates.map(c =>
                  c.copy(label =
                    if (c.patientId == "b")
                      "yes"
                    else
                      "no"
                  )
                )
              )
            )
      }
    val r = run(
      request()
        .copy(preset = Some("label"),minLabel = Some("yes"),limit = Some(1)),
      Seq(m)
    )
    r.results.map(_.patientId) mustBe Vector("b")
    r.pool.get
      .entries.map(_.patientId) mustBe Vector("b","a","c")
    r.pool.get
      .entries.map(_.rank) mustBe Vector(1,2,3)
    (r.counts.byLabel.contains(Map("yes" -> 1,"no" -> 2))) mustBe true
  }
  "Engine" must "preserve nullability for total and non-exhaustive outputs" in {
    val total = run(request("total"),Seq(new Total))
    (total.results.head
      .C.isEmpty && total.pool.isEmpty && total.counts.eligible.contains(3)) mustBe true
    val top = run(request("top"),Seq(new TopK))
    (top.counts.checked == 3 && top.counts.eligible.isEmpty && top.counts.byLabel.isEmpty) mustBe true
    (top.overview.isEmpty && top.pool.isEmpty) mustBe true
    val json = Json.toJson(top)
    ((json \ "overview")
      .get == JsNull && (json \ "counts" \ "byLabel")
      .get == JsNull) mustBe true
  }
  "Engine" must "check contract compatibility before validation, readiness and patient lookup" in {
    Validation.readRequest(Json.obj("contract" -> "v0")) mustBe
      Left(SimilarityError.Incompatible(List(Validation.Contract)))
    (Validation.readRequest(Json.arr())
      .isLeft) mustBe true
    (Validation.readRequest(Json.obj("contract" -> 2))
      .isLeft) mustBe true
    val e = engine(new Weighted)
    val source = new Source(e)
    source.current = None
    val service = e.bind(source)
    val bad = request()
      .copy(indexPatientId = "missing",parameters = Map("unknown" -> JsBoolean(true)))
    service.search(bad.copy(contract = "old"),"") mustBe
      Left(SimilarityError.Incompatible(List(Validation.Contract)))
    (service.search(bad,"")
      .left.toOption
      .get.isInstanceOf[SimilarityError.Invalid]) mustBe true
    service.search(
      request()
        .copy(indexPatientId = "missing"),
      ""
    ) mustBe Left(SimilarityError.NotReady)
    (service.indexPatient("missing",Some("unknown"),"")
      .left.toOption
      .get
      .isInstanceOf[SimilarityError.Invalid]) mustBe true
    service.indexPatient("missing",None,"") mustBe Left(SimilarityError.NotReady)
    source.current = Some(2L -> Vector.empty)
    (service.search(
      request()
        .copy(indexPatientId = "missing"),
      ""
    )
      .left.toOption
      .get
      .isInstanceOf[SimilarityError.NotFound]) mustBe true
    (service.search(
      request()
        .copy(useCase = UseCase.RD),
      ""
    )
      .left.toOption
      .get
      .isInstanceOf[SimilarityError.Invalid]) mustBe true
  }
  "Engine" must "validate parameters while permitting advanced, disabled and nondivisible values" in {
    val e = engine(new Weighted)
    val s = e.bind(new Source(e))
    def accepted(
      k: String,
      v: JsValue
    ): Boolean =
      s.search(
        request()
          .copy(parameters = Map(k -> v)),
        ""
      )
        .isRight
    (accepted("integer",JsNumber(BigDecimal("2.0")))) mustBe true
    (accepted("integer",JsNumber(5))) mustBe true
    (!accepted("integer",JsNumber(BigDecimal("2.5")))) mustBe true
    (!accepted("integer",JsNumber(11))) mustBe true
    (accepted("exponent",JsNumber(BigDecimal("1.3")))) mustBe true
    (!accepted("exponent",JsNumber(3))) mustBe true
    (!accepted("exponent",JsString("1"))) mustBe true
    (accepted("enum",JsString("b")) && !accepted("enum",JsString("c"))) mustBe true
    (accepted("w.one",JsNumber(BigDecimal("2.0"))) && !accepted("w.one",JsNumber(4))) mustBe true
    (accepted("sameGroup",JsBoolean(true)) && !accepted("sameGroup",JsNumber(1))) mustBe true
    (accepted("advanced",JsBoolean(true))) mustBe true
    (!accepted("hidden",JsBoolean(false))) mustBe true
    (accepted("list",Json.arr("Z","A","A")) && !accepted("list",Json.arr(1))) mustBe true
    val list = s.search(
      request()
        .copy(parameters = Map("list" -> Json.arr("Z","A","A"))),
      ""
    )
      .toOption
      .get
      .request.parameters("list")
    list mustBe Json.arr("A","Z")
    (run(request()
      .copy(parameters = Map("advanced" -> JsBoolean(true))))
      .pool.isEmpty) mustBe true
  }
  "Engine" must "check constraints, metric validation, weights and required states before canonicalization" in {
    val d = descriptor("weighted",true)
      .copy(constraints =
        Vector(Constraint(ConstraintKind.AT_LEAST_ONE_TRUE,Vector("sameGroup"),"Fallgruppe erforderlich."))
      )
    val m =
      new Weighted(d) {
        override def validate(
          p: Map[String,JsValue]
        ): List[String] =
          if (p("integer") == JsNumber(9))
            List("Neun verboten.")
          else
            Nil
      }
    val e = engine(m)
    val s = e.bind(new Source(e))
    s.search(request(),"") mustBe Left(SimilarityError.Invalid(List("Fallgruppe erforderlich.")))
    (s.search(
      request()
        .copy(parameters = Map("sameGroup" -> JsBoolean(true),"integer" -> JsNumber(9))),
      ""
    )
      .isLeft) mustBe true
    val zeros =
      modalities.map(m => "w." + m.id -> JsNumber(0))
        .toMap
    (runInvalid(request()
      .copy(parameters = zeros))) mustBe true
    (runInvalid(
      request()
        .copy(featureStates =
          Some((1 to 4)
            .map(i => s"absent$i" -> FeatureState.MUST)
            .toMap)
        )
    )) mustBe true
    (runInvalid(request()
      .copy(minLabel = Some("missing")))) mustBe true
    (runInvalid(request()
      .copy(limit = Some(0)))) mustBe true
    (runInvalid(request()
      .copy(limit = Some(201)))) mustBe true
  }
  private def runInvalid(
    r: SearchRequest
  ): Boolean = {
    val e = engine(new Weighted)
    e.bind(new Source(e))
      .search(r,"")
      .isLeft
  }
  "Engine" must "complete values in request, preset and default order and canonicalize supplied states" in {
    val e = engine(new Weighted)
    val s = e.bind(new Source(e))
    val view =
      s.indexPatient("q",None,"")
        .toOption
        .get
    view.request.parameters("integer") mustBe JsNumber(4)
    view.request.parameters("exponent") mustBe JsNumber(1)
    view.request.featureStates mustBe Map("gene:A" -> FeatureState.MUST)
    view.presetFeatureStates.keySet mustBe Set("score")
    s.search(
      request()
        .copy(preset = None),
      ""
    )
      .toOption
      .get.request.preset mustBe "score"
    (run()
      .request.featureStates.isEmpty) mustBe true
    val r = run(request()
      .copy(
        parameters = Map("integer" -> JsNumber(6)),
        featureStates = Some(
          Map("unknown" -> FeatureState.MUST,"gene:A" -> FeatureState.ON,"gene:B" -> FeatureState.IGNORE)
        )
      ))
    r.request.parameters("integer") mustBe JsNumber(6)
    r.request.featureStates mustBe Map("gene:B" -> FeatureState.IGNORE)
  }
  "Engine" must "check default preset constraints after readiness and patient lookup" in {
    val d = descriptor("weighted",true)
      .copy(
        constraints = Vector(Constraint(ConstraintKind.AT_LEAST_ONE_TRUE,Vector("sameGroup"),"Gruppe")),
        presets = descriptor("weighted",true)
          .presets
          .map(_.copy(values = ListMap("sameGroup" -> JsBoolean(false))))
      )
    val adapter =
      new Adapter {
        override val filters = Seq(filter.copy(default = JsBoolean(true)))
      }
    val e = new SimilarityEngine(adapter,Seq(new Weighted(d)),"weighted",Limits())
    val source = new Source(e)
    val s = e.bind(source)
    val r = request()
      .copy(preset = None)
    source.current = None
    s.search(r,"") mustBe Left(SimilarityError.NotReady)
    source.current = Some(1L -> records.map(e.entry))
    (s.search(r.copy(indexPatientId = "missing"),"")
      .left.toOption
      .get
      .isInstanceOf[SimilarityError.NotFound]) mustBe true
    s.search(r,"") mustBe Left(SimilarityError.Invalid(List("Gruppe")))
  }
  "Engine" must "reject invalid descriptor registrations" in {
    val d = descriptor("weighted",true)
    intercept[IllegalArgumentException] {
      engine(new Weighted {
        override def thresholdLabeler: Option[ThresholdLabeler] =
          Some(
            ThresholdLabeler(Vector("yes" -> 0.5,"no" -> 0.0))
          )
      })
    }
    intercept[IllegalArgumentException] {
      new SimilarityEngine(new Adapter,Seq(new Weighted),"weighted",Limits(1,2))
    }
    val bad = Vector(
      d.copy(aggregation = d.aggregation.copy(kind = "unknown")),
      d.copy(parameters = d.parameters.filterNot(_.id == "w.one")),
      d.copy(parameters = d.parameters :+ filter),
      d.copy(parameters =
        d.parameters.map(p =>
          if (p.id == "enum")
            p.copy(kind = "UNSEEN")
          else
            p
        )
      ),
      d.copy(labels = d.labels :+ d.labels.head
        .copy(id = "other")),
      d.copy(labels = d.labels :+ d.labels.head
        .copy(rank = 50)),
      d.copy(defaultMinLabel = "missing"),
      d.copy(hitMinRank = 50),
      d.copy(exhaustive = false),
      d.copy(presets = d.presets.map(_.copy(values = ListMap("unknown" -> JsBoolean(true))))),
      d.copy(presets = d.presets.map(_.copy(values = ListMap("integer" -> JsString("bad"))))),
      d.copy(constraints = Vector(Constraint(ConstraintKind.AT_LEAST_ONE_TRUE,Vector("missing"),"Falsch"))),
      d.copy(parameters =
        d.parameters.map(p =>
          if (p.id == "w.one")
            p.copy(options = Some(Vector(ParameterOption(JsNumber(4),"Falsch"))))
          else
            p
        )
      )
    )
    bad.foreach(x => intercept[IllegalArgumentException] { engine(new Weighted(x)) })
    intercept[IllegalArgumentException] { engine(new Weighted,new Weighted) }
    intercept[IllegalArgumentException] {
      new SimilarityEngine(new Adapter,Seq(new Weighted),"missing",Limits())
    }
    intercept[IllegalArgumentException] { ThresholdLabeler(Vector("a" -> 0.1,"b" -> 0.2)) }
  }
  "Engine" must "load matching providers, trim selections, preserve slot order and validate properties" in {
    val prefix = "dnpm.dip.similarity.mtb"
    try {
      sys.props.put(prefix + ".metric.default","weighted")
      sys.props.put(prefix + ".metrics"," , weighted,  ")
      SimilarityEngine.load(new Adapter)
        .metricIds mustBe Vector("weighted")
      sys.props.put(prefix + ".metrics","missing")
      intercept[IllegalArgumentException] { SimilarityEngine.load(new Adapter) }
      sys.props.put(prefix + ".metrics",", ")
      intercept[IllegalArgumentException] { SimilarityEngine.load(new Adapter) }
    } finally {
      sys.props.remove(prefix + ".metrics")
      sys.props.remove(prefix + ".metric.default")
      ()
    }
    val e = engine(new Weighted,new Total)
    (e.config.metrics.head
      .id == "weighted" && e.metricIds == Vector("weighted","total")) mustBe true
  }
  "Engine" must "infer a sole default and require an explicit selected default for several metrics" in {
    val selection = "dnpm.dip.similarity.mtb.metrics"
    val default = "dnpm.dip.similarity.mtb.metric.default"
    val previousSelection = sys.props.get(selection)
    val previousDefault = sys.props.get(default)
    try {
      sys.props.remove(default)
      sys.props.put(selection,"weighted")
      SimilarityEngine.load(new Adapter).config.defaultMetric mustBe "weighted"
      sys.props.put(selection,"weighted,total")
      intercept[IllegalArgumentException](SimilarityEngine.load(new Adapter))
        .getMessage must include(default)
      sys.props.put(default,"total")
      val loaded = SimilarityEngine.load(new Adapter)
      loaded.metricIds mustBe Vector("weighted","total")
      loaded.config.defaultMetric mustBe "total"
      sys.props.put(default,"absent")
      intercept[IllegalArgumentException](SimilarityEngine.load(new Adapter))
        .getMessage must include("absent")
    } finally {
      previousSelection.fold(sys.props.remove(selection))(value => sys.props.put(selection,value)): Unit
      previousDefault.fold(sys.props.remove(default))(value => sys.props.put(default,value)): Unit
    }
  }
  "Engine" must "supply providers with records of their own use case" in {
    val adapter =
      new UseCaseAdapter[String,String] {
        val useCase = "RD"
        def patientId(
          r: String
        ): String =
          r
        def entry(
          r: String
        ): String =
          r
        def summary(
          r: String
        ): JsObject =
          Json.obj("id" -> r)
        def overview(
          hits: IndexedSeq[String]
        ): JsObject =
          Json.obj("hits" -> hits.size)
        val filters: Seq[ParameterSpec] = Seq.empty
        val constraints: Seq[Constraint] = Seq.empty
        def admits(
          c: String,
          q: String,
          v: Map[String,JsValue]
        ): Boolean =
          true
      }
    val key = "dnpm.dip.similarity.rd.metric.default"
    try {
      sys.props.put(key,"rd-test")
      val e = SimilarityEngine.load(adapter)
      e.metricIds mustBe Vector("rd-test")
      val source =
        new CohortSource[EngineEntry[String]] {
          def snapshot: Option[(Long,IndexedSeq[EngineEntry[String]])] =
            Some(
              1L -> Vector(e.entry("p"),e.entry("q"))
            )
        }
      val result =
        e.bind(source)
          .search(
            request("rd-test")
              .copy(useCase = UseCase.RD),
            ""
          )
          .toOption
          .get
      result.results.map(_.patientId) mustBe Vector("p")
    } finally {
      sys.props.remove(key)
      ()
    }
  }
  "Engine" must "isolate representation failures by metric and propagate adapter failures" in {
    val e = engine(new Weighted,new Total)
    val source = new Source(e,records :+ TestRecord("broken",Set("A"),"x"))
    val s = e.bind(source)
    s.search(request(),"")
      .toOption
      .get.counts.checked mustBe 3
    s.search(request("total"),"")
      .toOption
      .get.counts.checked mustBe 4
    (s.indexPatient("broken",Some("weighted"),"")
      .isLeft) mustBe true
    (s.indexPatient("broken",Some("total"),"")
      .isRight) mustBe true
    val a =
      new Adapter {
        override def entry(
          r: TestRecord
        ): TestRecord =
          throw new IllegalStateException("adapter")
      }
    intercept[IllegalStateException] {
      new SimilarityEngine(a,Seq(new Total),"total",Limits())
        .entry(records.head)
    }
  }
  private def withThreads[A](
    f: ExecutionContext => A
  ): A = {
    val pool = Executors.newFixedThreadPool(2)
    try f(ExecutionContext.fromExecutor(pool))
    finally {
      pool.shutdownNow()
      ()
    }
  }
  "Engine" must "score different metrics concurrently" in {
    withThreads { implicit ec =>
      val entered = new CountDownLatch(1)
      val completed = new CountDownLatch(1)
      val blocked =
        new Total {
          override def score(
            c: Cohort[TestRecord],
            p: Unit,
            q: TestRecord,
            r: MetricRequest
          ): Either[SimilarityError,MetricResult] = {
            entered.countDown()
            (completed.await(5,TimeUnit.SECONDS)) mustBe true
            super.score(c,p,q,r)
          }
        }
      val e = engine(blocked,new Weighted)
      val s = e.bind(new Source(e))
      val first = Future(s.search(request("total"),""))
      (entered.await(5,TimeUnit.SECONDS)) mustBe true
      val second = Future {
        try s.search(request(),"")
        finally completed.countDown()
      }
      (Await.result(first,10.seconds)
        .isRight) mustBe true
      (Await.result(second,10.seconds)
          .isRight) mustBe true
    }
  }
  "Engine" must "score different parameter profiles concurrently within one metric" in {
    withThreads { implicit ec =>
      val barrier = new CyclicBarrier(2)
      val metric =
        new Total {
          override def score(
            c: Cohort[TestRecord],
            p: Unit,
            q: TestRecord,
            r: MetricRequest
          ): Either[SimilarityError,MetricResult] = {
            barrier.await(5,TimeUnit.SECONDS)
            super.score(c,p,q,r)
          }
        }
      val e = engine(metric)
      val s = e.bind(new Source(e))
      val results = (1 to 2)
        .map(n =>
          Future(s.search(
            request("total")
              .copy(parameters = Map("integer" -> JsNumber(n))),
            ""
          ))
        )
      (Await.result(Future.sequence(results),10.seconds)
          .forall(_.isRight)) mustBe true
    }
  }
  "Engine" must "retry delayed snapshots without preparing older cohorts" in {
    withThreads { implicit ec =>
      val captured = new CountDownLatch(1)
      val release = new CountDownLatch(1)
      val versions = new ConcurrentLinkedQueue[Long]()
      val metric =
        new TopK {
          override def prepare(
            c: Cohort[TestRecord]
          ): Prepared = {
            versions.add(c.version); super.prepare(c)
          }
        }
      val e = engine(metric)
      val entries = records.map(e.entry)
      val reads = new AtomicInteger(0)
      val source =
        new CohortSource[EngineEntry[TestRecord]] {
          def snapshot: Option[(Long,IndexedSeq[EngineEntry[TestRecord]])] = {
            if (reads.incrementAndGet() == 1) {
              captured.countDown()
              (release.await(5,TimeUnit.SECONDS)) mustBe true
              Some(1L -> entries)
            } else
              Some(2L -> entries)
          }
        }
      val s = e.bind(source)
      val old = Future(s.search(request("top"),""))
      (captured.await(5,TimeUnit.SECONDS)) mustBe true
      val newer = Future {
        try s.search(request("top"),"")
        finally release.countDown()
      }
      (Await.result(newer,10.seconds)
        .isRight) mustBe true
      (Await.result(old,10.seconds)
        .isRight) mustBe true
      versions.toArray.toVector mustBe Vector(2L)
      reads.get mustBe 3
    }
  }
  "Engine" must "fail persistently stale snapshots after bounded retries" in {
    val metric = new TopK
    val e = engine(metric)
    val entries = records.map(e.entry)
    val reads = new AtomicInteger(0)
    val source =
      new CohortSource[EngineEntry[TestRecord]] {
        def snapshot: Option[(Long,IndexedSeq[EngineEntry[TestRecord]])] =
          Some(
            (if (reads.incrementAndGet() == 1)
               2L
             else
               1L) -> entries
          )
      }
    val s = e.bind(source)
    (s.search(request("top"),"")
      .isRight) mustBe true
    intercept[IllegalStateException] { s.search(request("top"),"") }
    (reads.get <= 5 && metric.prepares.get == 1) mustBe true
  }
  "Engine" must "prepare once for concurrent callers and invalidate bounded caches on version changes" in {
    implicit val ec: ExecutionContext = ExecutionContext.global
    val metric = new TopK
    val e = engine(metric)
    val source = new Source(e)
    val s = e.bind(source)
    val results = Await
      .result(
        Future.sequence((1 to 16)
          .map(_ => Future(s.search(request("top"),"")))),
        10.seconds
      )
    (results.forall(_ == results.head)) mustBe true
    (metric.prepares.get == 1 && metric.scores.get >= 1 && metric.scores.get <= 16) mustBe true
    (1 to 33)
      .foreach(n =>
        (s.search(
          request("top")
            .copy(limit = Some(n)),
          ""
        )
          .isRight) mustBe true
      )
    val scored = metric.scores.get
    (s.search(
      request("top")
        .copy(limit = Some(1)),
      ""
    )
      .isRight) mustBe true
    metric.scores.get mustBe scored + 1
    source.current = Some(2L -> records.map(e.entry))
    (s.search(request("top"),"")
      .isRight) mustBe true
    metric.prepares.get mustBe 2
  }
  "Engine" must "retry failed preparation on subsequent requests and cohort versions" in {
    val calls = new AtomicInteger(0)
    val metric =
      new TopK {
        override def prepare(
          c: Cohort[TestRecord]
        ): Prepared = {
          calls.incrementAndGet(); throw new IllegalStateException("prepare failed")
        }
      }
    val e = engine(metric)
    val source = new Source(e)
    val service = e.bind(source)
    (1 to 2)
      .foreach(_ => intercept[IllegalStateException] { service.search(request("top"),"") })
    calls.get mustBe 2
    source.current = Some(2L -> records.map(e.entry))
    intercept[IllegalStateException] { service.search(request("top"),"") }
    calls.get mustBe 3
  }
  "Engine" must "report metric output violations as server errors" in {
    val bads = Vector[CandidateScore => CandidateScore](
      c => c.copy(patientId = "q"),
      c => c.copy(label = "unknown"),
      c => c.copy(total = Some(1)),
      c => c.copy(modalities = c.modalities.reverse),
      c => c.copy(modalities = c.modalities.map(_.copy(s = Some(Double.NaN))))
    )
    bads.foreach { change =>
      val m =
        new Weighted {
          override def score(
            c: Cohort[TestRecord],
            p: Unit,
            q: TestRecord,
            r: MetricRequest
          ): Either[SimilarityError,MetricResult] =
            super.score(c,p,q,r)
              .map(x => x.copy(candidates = x.candidates.map(change)))
        }
      val e = engine(m)
      intercept[IllegalStateException] {
        e.bind(new Source(e))
          .search(request(),"")
      }
    }
    val m =
      new Weighted {
        override def score(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,MetricResult] =
          super.score(c,p,q,r)
            .map(x => x.copy(candidates = x.candidates ++ x.candidates))
      }
    val e = engine(m)
    intercept[IllegalStateException] {
      e.bind(new Source(e))
        .search(request(),"")
    }
  }
  "Engine" must "satisfy metric laws for weighted, threshold total and prepared top-k metrics" in {
    Seq(new Weighted,new Total,new TopK)
      .foreach(m =>
        (MetricLaws.check(new Adapter,m,records,4242)
          .isEmpty) mustBe true
      )
  }
  "Engine" must "load additional aggregation strategies through service providers" in {
    val d = descriptor("custom",true)
    val custom = new Weighted(d.copy(aggregation = d.aggregation.copy(kind = "TEST_SUM")))
    val r = run(request("custom"),Seq(custom))
    (r.results.head
      .S == 1.0 && r.pool.isEmpty) mustBe true
  }
  "Engine" must "sort non-default metrics by code points independently of slot order" in {
    val e = engine(
      new Total(descriptor("z",false)),
      new Total(descriptor("b",false)),
      new Total(descriptor("a",false))
    )
    e.metricIds mustBe Vector("z","b","a")
    e.config.metrics.map(_.id) mustBe Vector("z","a","b")
  }
  "Engine" must "read feature flag changes dynamically" in {
    val old = sys.props.get(SimilarityFeature.property)
    try {
      sys.props.put(SimilarityFeature.property," TRUE ")
      (SimilarityFeature.enabled) mustBe true
      sys.props.put(SimilarityFeature.property,"false")
      (!SimilarityFeature.enabled) mustBe true
    } finally {
      old.fold { sys.props.remove(SimilarityFeature.property) }(v => {
        sys.props.put(SimilarityFeature.property,v)
      })
      ()
    }
  }
}

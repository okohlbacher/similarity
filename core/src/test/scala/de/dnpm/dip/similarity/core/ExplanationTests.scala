package de.dnpm.dip.similarity.core


import scala.collection.immutable.ListMap
import java.lang.Math.nextUp
import java.util.concurrent.atomic.{
  AtomicBoolean,
  AtomicInteger
}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._
import TestKit._


class ExplanationTests extends AnyFlatSpec with Matchers
{
  "Explanation" must "check rerank after completing the default preset" in {
    val base = descriptor("weighted",true)
    val d = base.copy(presets =
      base.presets.map(p => p.copy(values = ListMap("w.two" -> JsNumber(0),"w.three" -> JsNumber(0))))
    )
    val e = engine(new Weighted(d))
    val source = new Source(e)
    val s = e.bind(source)
    val r = ExplanationRequest.of(
      request()
        .copy(preset = None),
      Map("w.one" -> JsNumber(0)),
      "a"
    )
    source.current = None
    s.explain(r,"") mustBe Left(SimilarityError.NotReady)
    source.current = Some(1L -> records.map(e.entry))
    invalid(s.explain(r,"")) mustBe List("Mindestens ein Gewicht muss größer als null sein.")
    (s.explain(r.copy(rerank = Map("w.one" -> JsNumber(2))),"")
      .isRight) mustBe true
  }
  "Explanation" must "cap unknown parameter and rerank errors at one hundred issues" in {
    val e = engine(new Weighted)
    val source = new Source(e)
    source.current = None
    val s = e.bind(source)
    val unknown =
      (0 until 150)
        .map(i => f"unknown-$i%03d" -> JsNumber(1))
        .toMap
    val search =
      s.search(
        request()
          .copy(parameters = unknown),
        ""
      ) match {
        case Left(SimilarityError.Invalid(messages)) => messages
        case other => fail(s"Expected Invalid, got $other")
      }
    val rerank = invalid(s.explain(req.copy(rerank = unknown),""))
    for (
      (messages,prefix) <- Vector(
        search -> "Unbekannter Parameter: ",
        rerank -> "Unbekannter Gewichtsparameter: "
      )
    ) {
      messages.size mustBe 100
      messages.take(99) mustBe (0 until 99)
        .map(i => prefix + f"unknown-$i%03d")
        .toList
      messages.last mustBe "… und 51 weitere"
    }
    val combined = invalid(
      s.explain(req.copy(search = req.search.copy(parameters = unknown),rerank = unknown),"")
    )
    (combined.size == 100 && combined.last == "… und 201 weitere") mustBe true
    Validation.limitIssues(List.fill(100)("issue"))
      .size mustBe 100
  }
  private def req: ExplanationRequest =
    ExplanationRequest.of(request(),Map.empty,"a")
  private def invalid(
    value: Either[SimilarityError,ExplanationResult]
  ): List[String] =
    value match {
      case Left(SimilarityError.Invalid(messages)) => messages
      case other => fail(s"Expected Invalid, got $other")
    }
  "Explanation" must "check the contract before typed parsing and require request members" in {
    for (json <- Vector(Json.arr(),JsNull,Json.obj(),Json.obj("contract" -> 3)))
      (Validation.readExplanationRequest(json)
        .left.toOption
        .exists(_.isInstanceOf[SimilarityError.Invalid])) mustBe true
    Validation.readExplanationRequest(Json.obj("contract" -> "v0.2")) mustBe
      Left(SimilarityError.Incompatible(List(Validation.Contract)))
    val json = Json.toJsObject(req)
    Validation.readExplanationRequest(json) mustBe Right(req)
    for (key <- Vector("useCase","indexPatientId","parameters","rerank","patientId"))
      (Validation.readExplanationRequest(json - key)
        .isLeft) mustBe true
    val minimal = ExplanationRequest.of(
      request()
        .copy(metric = None,preset = None,featureStates = None,minLabel = None,limit = None),
      Map.empty,
      "a"
    )
    Json.toJsObject(minimal)
      .fields.map(_._1) mustBe
      Vector("contract","useCase","indexPatientId","parameters","rerank","patientId")
    minimal.search mustBe request()
      .copy(metric = None,preset = None,featureStates = None,minLabel = None,limit = None)
  }
  "Explanation" must "validate search errors before readiness, rerank keys and zero weights" in {
    val e = engine(new Weighted)
    val source = new Source(e)
    source.current = None
    val s = e.bind(source)
    s.explain(req.copy(search = req.search.copy(contract = "v0.2",useCase = UseCase.RD)),"") mustBe
      Left(SimilarityError.Incompatible(List(Validation.Contract)))
    (invalid(s.explain(req.copy(search = req.search.copy(useCase = UseCase.RD)),""))
      .head
      .contains("Anwendungsfall")) mustBe true
    (invalid(s.explain(req.copy(search = req.search.copy(metric = Some("absent"))),""))
      .head
      .contains("Metrik")) mustBe true
    val bad = req.copy(
      search = req.search.copy(preset = Some("absent")),
      rerank = Map("z" -> JsNumber(1),"integer" -> JsNumber(2),"w.one" -> JsNumber(4))
    )
    invalid(s.explain(bad,"")) mustBe List(
      "Unbekannte Voreinstellung: absent",
      "Unbekannter Gewichtsparameter: integer",
      "Ungültiger Wert: w.one",
      "Unbekannter Gewichtsparameter: z"
    )
    val zeros =
      modalities.map(m => "w." + m.id -> JsNumber(0))
        .toMap
    invalid(s.explain(req.copy(rerank = zeros),"")) mustBe
      List("Mindestens ein Gewicht muss größer als null sein.")
    s.explain(req,"") mustBe Left(SimilarityError.NotReady)
    source.current = Some(1L -> (records :+ TestRecord("broken",Set.empty,"x"))
      .map(e.entry))
    (s.explain(req.copy(search = req.search.copy(indexPatientId = "missing")),"")
      .left.toOption
      .exists(_.isInstanceOf[SimilarityError.NotFound])) mustBe true
    (invalid(s.explain(req.copy(search = req.search.copy(indexPatientId = "broken")),""))
      .head
      .contains("Patientendarstellung")) mustBe true
  }
  "Explanation" must "check the default preset before pool and candidate checks" in {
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
    val r = req.copy(search = req.search.copy(preset = None),patientId = "missing")
    source.current = None
    s.explain(r,"") mustBe Left(SimilarityError.NotReady)
    source.current = Some(1L -> records.map(e.entry))
    invalid(s.explain(r,"")) mustBe List("Gruppe")
  }
  "Explanation" must "reject nonempty rerank without a pool including unchanged values" in {
    val e = engine(new Weighted)
    val s = e.bind(new Source(e))
    val blocked = req.copy(
      search = req.search.copy(parameters = Map("advanced" -> JsBoolean(true))),
      rerank = Map("w.one" -> JsNumber(1)),
      patientId = "missing"
    )
    invalid(s.explain(blocked,"")) mustBe List("Für diese Suche ist keine lokale Neusortierung möglich.")
    val weight = parameter("rankWeight","WEIGHT_STEP",JsNumber(1))
      .copy(options = Some(Vector(ParameterOption(JsNumber(1),"1"))))
    val total =
      new Total(descriptor("total",false)
        .copy(parameters =
          descriptor("total",false)
            .parameters :+ weight
        ))
    val top =
      new TopK {
        override val descriptor: MetricDescriptor = TestKit.descriptor("top",false,false)
          .copy(parameters =
            TestKit.descriptor("top",false,false)
              .parameters :+ weight
          )
      }
    for (m <- Vector(total,top)) {
      val engine = TestKit.engine(m)
      val service = engine.bind(new Source(engine))
      val r = ExplanationRequest.of(request(m.descriptor.id),Map("rankWeight" -> JsNumber(1)),"missing")
      invalid(service.explain(r,"")) mustBe List("Für diese Suche ist keine lokale Neusortierung möglich.")
      (service.explain(r.copy(rerank = Map.empty,patientId = "a"),"")
        .isRight) mustBe true
    }
  }
  "Explanation" must "exclude candidates outside the visible result list" in {
    val e = engine(new Weighted)
    val s = e.bind(new Source(e))
    def absent(
      r: ExplanationRequest
    ): Unit = {
      s.explain(r,"") mustBe Left(SimilarityError.NotFound("Vergleichsfall nicht in der Ergebnisliste."))
      ()
    }
    for (id <- Vector("q","missing"))
      absent(req.copy(patientId = id))
    absent(
      req.copy(search = req.search.copy(parameters = Map("sameGroup" -> JsBoolean(true))),patientId = "b")
    )
    absent(req.copy(search = req.search.copy(minLabel = Some("yes")),patientId = "c"))
    absent(req.copy(search = req.search.copy(limit = Some(1)),patientId = "b"))
    val r = request()
      .copy(limit = Some(1))
    val result =
      s.search(r,"")
        .toOption
        .get
    val outside =
      result.pool.get
        .entries.find(x => !result.results.exists(_.patientId == x.patientId))
        .get
    absent(ExplanationRequest.of(r,Map.empty,outside.patientId))
    absent(ExplanationRequest.of(r,Map("w.one" -> JsNumber(2)),outside.patientId))
  }
  "Explanation" must "explain one cohort position in one call on cache hits for arbitrary cohort order" in {
    val m = new Probe
    val e = engine(m)
    val s = e.bind(new Source(e,records.reverse))
    val result =
      s.search(request(),"")
        .toOption
        .get
    val scans = m.scans
    m.explained = Vector.empty
    val explained =
      s.explain(req,"")
        .toOption
        .get
    (m.scans == scans && m.explained == Vector(Vector(0))) mustBe true
    CompactRow.of(explained.row) mustBe result.results.head
    explained.request mustBe result.request
    MetricLaws.explainedRows(s,request(),result)
      .map(CompactRow.of) mustBe result.results
    s.explain(req.copy(rerank = Map("w.one" -> JsNumber(BigDecimal("2.0")))),"")
      .toOption
      .get.request
      .parameters("w.one") mustBe JsNumber(2)
  }
  "Explanation" must "reject a one-bit score difference in explanations on cache hits and misses" in {
    val corrupt = new AtomicBoolean(false)
    val m =
      new Probe {
        override def change(
          rows: IndexedSeq[CandidateScore]
        ): IndexedSeq[CandidateScore] =
          if (!corrupt.get())
            rows
          else
            rows.map(c => c.copy(modalities = c.modalities.map(m => m.copy(s = m.s.map(nextUp)))))
      }
    val e = engine(m)
    val s = e.bind(new Source(e))
    (s.search(request(),"")
      .isRight) mustBe true
    corrupt.set(true)
    intercept[IllegalStateException] { s.explain(req,"") }
    intercept[IllegalStateException] {
      s.explain(req.copy(search = req.search.copy(limit = Some(1))),"")
    }
  }
  "Explanation" must
    "explain candidates entering from the reranked pool with filtered and contiguous ranks" in {
      val m =
        new Weighted {
          override def score(
            c: Cohort[TestRecord],
            p: Unit,
            q: TestRecord,
            r: MetricRequest
          ): Either[SimilarityError,MetricResult] =
            super.score(c,p,q,r)
              .map(x =>
                x.copy(candidates = x.candidates.map { row =>
                  val scores =
                    if (row.patientId == "a")
                      Vector(0.1,0.9,0.9)
                    else if (row.patientId == "b")
                      Vector(0.9,0.1,0.1)
                    else
                      Vector(0.0,0.0,0.0)
                  row.copy(modalities =
                    row.modalities.zip(scores)
                      .map {
                        case (m,s) => m.copy(s = Some(s))
                      }
                  )
                })
              )
        }
      val e = engine(m)
      val s = e.bind(new Source(e))
      val r = request()
        .copy(minLabel = Some("yes"),limit = Some(1))
      val result =
        s.search(r,"")
          .toOption
          .get
      result.results.map(_.patientId) mustBe Vector("a")
      val rerank = Map("w.one" -> JsNumber(3),"w.two" -> JsNumber(0),"w.three" -> JsNumber(0))
      val ranked = result.request.copy(parameters = result.request.parameters ++ rerank)
      val visible = WeightedSum.rerank(m.descriptor,result.pool.get
        .entries,ranked)
        .filter(_.label == "yes")
        .take(1)
        .map(_.copy(rank = 1))
      visible.map(_.patientId) mustBe Vector("b")
      val explained =
        s.explain(ExplanationRequest.of(r,rerank,"b"),"")
          .toOption
          .get
      (explained.request == ranked && CompactRow.of(explained.row) == visible.head) mustBe true
      (s.explain(ExplanationRequest.of(r,rerank,"a"),"")
        .left.toOption
        .exists(_.isInstanceOf[SimilarityError.NotFound])) mustBe true
      (MetricLaws.check(new Adapter,m,records,4242)
        .isEmpty) mustBe true
    }
  "Explanation" must
    "retry stale snapshots three times and fail when the source never catches up" in {
      val e = engine(new Weighted)
      val source = new Source(e)
      val s = e.bind(source)
      source.current = Some(2L -> records.map(e.entry))
      (s.search(request(),"")
        .isRight) mustBe true
      val reads = new AtomicInteger(0)
      val delayed = e.bind(new CohortSource[EngineEntry[TestRecord]] {
        def snapshot: Option[(Long,IndexedSeq[EngineEntry[TestRecord]])] = {
          reads.incrementAndGet()
          Some(
            (if (reads.get() < 3)
               1L
             else
               2L) -> records.map(e.entry)
          )
        }
      })
      (delayed.explain(req,"")
        .isRight && reads.get() == 3) mustBe true
      source.current = Some(1L -> records.map(e.entry))
      intercept[IllegalStateException] { s.explain(req,"") }
    }
}

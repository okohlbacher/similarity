package de.dnpm.dip.similarity.core


import play.api.libs.json._
import scala.collection.immutable.ListMap
import java.util.concurrent.atomic.{
  AtomicInteger,
  AtomicReference
}


/** Doubles cover weighted modalities, threshold-labelled metric totals and prepared non-exhaustive top-k paths. */
object TestKit
{
  def withCache[A](
    size: Option[String]
  )(
      body: => A
  ): A =
    classOf[System]
      .synchronized {
        val cacheProperty = "dnpm.dip.similarity.cache.results"
        val previous = sys.props.get(cacheProperty)
        size.fold { sys.props.remove(cacheProperty) }(s => { sys.props.put(cacheProperty,s) })
        try body
        finally {
          previous.fold { sys.props.remove(cacheProperty) }(s => {
            sys.props.put(cacheProperty,s)
          })
          ()
        }
      }
  val explanation = Explanation(Vector.empty,Vector.empty,Vector.empty,None)
  def parameter(
    id: String,
    kind: String,
    default: JsValue,
    modality: Option[String] = None
  ): ParameterSpec =
    ParameterSpec(
      id,
      kind,
      modality,
      id,
      None,
      None,
      None,
      false,
      None,
      None,
      None,
      default,
      Visibility.USER,
      None
    )
  val filter: ParameterSpec = parameter("sameGroup","BOOLEAN",JsBoolean(false))
  class Adapter
  (
    val useCase: String = "MTB"
  ) extends UseCaseAdapter[TestRecord,TestRecord]
  {
    def patientId(
      r: TestRecord
    ): String =
      r.id
    def entry(
      r: TestRecord
    ): TestRecord =
      r
    def summary(
      e: TestRecord
    ): JsObject =
      Json.obj(
        "ageYears" -> JsNull,
        "ageBand" -> JsNull,
        "sex" -> Json.obj("code" -> "unknown","display" -> "unbekannt"),
        "vitalStatus" -> Json.obj("code" -> "alive","display" -> "lebend"),
        "managingSite" -> JsNull,
        "mainDiagnosis" -> JsNull,
        "diagnoses" -> JsNull,
        "verificationStatus" -> JsNull,
        "lastRecommendation" -> JsNull,
        "bestResponse" -> JsNull,
        "genes" -> JsNull
      )
    def overview(
      hits: IndexedSeq[TestRecord]
    ): JsObject =
      Json.obj(
        "hits" -> hits.size,
        "withRecommendation" -> 0,
        "therapyStarted" -> 0,
        "evaluable" -> 0,
        "responders" -> 0,
        "bestResponse" -> Json.obj("CR" -> 0,"PR" -> 0,"MR" -> 0,"SD" -> 0,"PD" -> 0),
        "byVerificationStatus" -> JsNull,
        "topDiagnoses" -> JsNull,
        "topGenes" -> JsNull
      )
    val filters: Seq[ParameterSpec] = Seq(filter)
    val constraints: Seq[Constraint] = Seq.empty
    def admits(
      c: TestRecord,
      q: TestRecord,
      v: Map[String,JsValue]
    ): Boolean =
      !v("sameGroup")
        .as[Boolean] || c.group == q.group
  }
  val records: IndexedSeq[TestRecord] = Vector(
    TestRecord("q",Set("A","B"),"x"),
    TestRecord("a",Set("A","B"),"x"),
    TestRecord("b",Set("A"),"y"),
    TestRecord("c",Set.empty,"x")
  )
  val modalities: IndexedSeq[Modality] = Vector("one","two","three")
    .map(id => Modality(id,id,"unknown-icon"))
  val labels: IndexedSeq[Label] = Vector(
    Label("yes",7,"Treffer","",LabelTone.HIGH),
    Label("no",2,"Keine","",LabelTone.NONE)
  )
  def descriptor(
    id: String,
    weighted: Boolean,
    exhaustive: Boolean = true
  ): MetricDescriptor = {
    val weights = modalities.map(m =>
      parameter("w." + m.id,"WEIGHT_STEP",JsNumber(1),Some(m.id))
        .copy(
          options = Some((0 to 3)
            .map(i => ParameterOption(JsNumber(i),i.toString))),
          ordered = true
        )
    )
    val params = Vector(
      parameter("exponent","NUMBER",JsNumber(1))
        .copy(min = Some(0.5),max = Some(2),step = Some(0.5)),
      parameter("integer","INTEGER",JsNumber(2))
        .copy(min = Some(0),max = Some(10),step = Some(3)),
      parameter("enum","ENUM",JsString("a"))
        .copy(options =
          Some(Vector(ParameterOption(JsString("a"),"A"),ParameterOption(JsString("b"),"B")))
        ),
      parameter("list","STRING_LIST",Json.arr()),
      parameter("hidden","BOOLEAN",JsBoolean(false))
        .copy(visibility = Visibility.HIDDEN),
      parameter("advanced","BOOLEAN",JsBoolean(false))
        .copy(
          visibility = Visibility.ADVANCED,
          enabledWhen = Some(EnabledWhen("sameGroup",JsBoolean(false)))
        )
    )
    MetricDescriptor(
      id = id,
      version = "1",
      label = "Test",
      description = "Testmetrik",
      exhaustive = exhaustive,
      modalities =
        if (weighted)
          modalities
        else
          Vector.empty,
      modalityScale = ModalityScale(ScaleKind.UNIT_INTERVAL,None),
      parameters =
        if (weighted)
          weights ++ params
        else
          params,
      constraints = Vector.empty,
      presets = Vector(
        Preset("score","Punktzahl",SortMode.SCORE,ListMap("integer" -> JsNumber(4)),true),
        Preset("label","Bewertung",SortMode.LABEL,ListMap.empty,false)
      ),
      labels = labels,
      hitMinRank = 7,
      defaultMinLabel = "no",
      aggregation =
        if (weighted)
          Aggregation("WEIGHTED_SUM",Some(Vector(0,1,3,5)),Some(2),Vector("advanced"))
        else
          Aggregation("METRIC_TOTAL",None,None,Vector.empty),
      featureStates = FeatureStateSpec(Vector(FeatureState.MUST,FeatureState.IGNORE),3),
      resources = ListMap("test" -> "1")
    )
  }
  class Weighted
  (
    val descriptor: MetricDescriptor = TestKit.descriptor("weighted",true)
  ) extends Unprepared[TestRecord]
  {
    type Repr = TestRecord
    def represent(
      r: TestRecord
    ): TestRecord = {
      if (r.id == "broken")
        throw new IllegalArgumentException("broken");
      r
    }
    def defaultPreset(
      q: TestRecord
    ): String =
      "score"
    override def defaultFeatureStates(
      q: TestRecord,
      preset: String
    ): Map[String,FeatureState.Value] =
      if (preset == "score")
        Map("gene:A" -> FeatureState.MUST)
      else
        Map.empty
    def queryFeatures(
      q: TestRecord,
      r: MetricRequest
    ): QueryDescription =
      QueryDescription(
        q.genes.toVector
          .sorted.map(g =>
            QueryFeature(
              "gene:" + g,
              Some("one"),
              g,
              None,
              !r.featureStates.get("gene:" + g)
                .contains(FeatureState.IGNORE),
              true,
              None
            )
          ) ++ Vector("two","three")
          .map(id => QueryFeature("feature:" + id,Some(id),id,None,true,false,None)),
        List(Warning("Q","Hinweis",List("B","A","A"))),
        None
      )
    def score(
      c: Cohort[TestRecord],
      p: Unit,
      q: TestRecord,
      r: MetricRequest
    ): Either[SimilarityError,MetricResult] =
      Right(MetricResult(
        c.ids.zip(c.members)
          .filter(x => r.eligible(x._1))
          .map {
            case (id,rec) =>
              val s =
                rec.genes.intersect(q.genes)
                  .size.toDouble / q.genes.size.max(1)
                  .toDouble
              CandidateScore(
                id,
                if (s >= 0.5)
                  "yes"
                else
                  "no",
                descriptor.modalities.zipWithIndex
                  .map {
                  case (m,i) => ModalityScore(m.id,Some(s),true,i,explanation)
                },
                None,
                None
              )
          },
        List(Warning("Q","Andere",Nil),Warning("A","A",Nil))
      ))
  }
  class Probe extends Weighted
  {
    private val scanCount = new AtomicInteger(0)
    private val scoreCount = new AtomicInteger(0)
    private val explainedPositions = new AtomicReference(Vector.empty[IndexedSeq[Int]])
    def scans: Int =
      scanCount.get()
    def scans_=(count: Int): Unit =
      scanCount.set(count)
    def scores: Int =
      scoreCount.get()
    def explained: Vector[IndexedSeq[Int]] =
      explainedPositions.get()
    def explained_=(positions: Vector[IndexedSeq[Int]]): Unit =
      explainedPositions.set(positions)
    def change(
      rows: IndexedSeq[CandidateScore]
    ): IndexedSeq[CandidateScore] =
      rows
    override def score(
      c: Cohort[TestRecord],
      p: Unit,
      q: TestRecord,
      r: MetricRequest
    ): Either[SimilarityError,MetricResult] = {
      scoreCount.incrementAndGet()
      super.score(c,p,q,r)
    }
    override def scan(
      c: Cohort[TestRecord],
      p: Unit,
      q: TestRecord,
      r: MetricRequest
    ): Either[SimilarityError,Scan] = {
      scanCount.incrementAndGet()
      super.scan(c,p,q,r)
        .map(s =>
          new Scan(
            s.table,
            s.warnings,
            ps => {
              explained :+= ps
              change(s.explain(ps))
            }
          )
        )
    }
    override def explain(
      c: Cohort[TestRecord],
      p: Unit,
      q: TestRecord,
      r: MetricRequest,
      ps: IndexedSeq[Int]
    ): Either[SimilarityError,IndexedSeq[CandidateScore]] = {
      explained :+= ps
      super.scan(c,p,q,r)
        .map(s => change(s.explain(ps)))
    }
  }
  class Total
  (
    val descriptor: MetricDescriptor = TestKit.descriptor("total",false)
  ) extends Unprepared[TestRecord]
  {
    type Repr = TestRecord
    val labeler = ThresholdLabeler(Vector("yes" -> 0.5,"no" -> 0.0))
    override def thresholdLabeler: Option[ThresholdLabeler] =
      Some(labeler)
    def represent(
      r: TestRecord
    ): TestRecord =
      r
    def defaultPreset(
      q: TestRecord
    ): String =
      "score"
    def queryFeatures(
      q: TestRecord,
      r: MetricRequest
    ): QueryDescription =
      QueryDescription(Vector.empty,Nil,None)
    def score(
      c: Cohort[TestRecord],
      p: Unit,
      q: TestRecord,
      r: MetricRequest
    ): Either[SimilarityError,MetricResult] =
      Right(MetricResult(
        c.members.filter(x => r.eligible(x.id))
          .map { rec =>
            val total =
              rec.genes.intersect(q.genes)
                .size.toDouble / q.genes.size.max(1)
                .toDouble
            CandidateScore(rec.id,labeler.label(total),Vector.empty,Some(total),Some(explanation))
          },
        Nil
      ))
  }
  case class Prepared
  (
    ids: IndexedSeq[String]
  )
  class TopK extends SimilarityMetric[TestRecord]
  {
    type Repr = TestRecord
    type Prepared = TestKit.Prepared
    val prepares = new AtomicInteger(0)
    val scores = new AtomicInteger(0)
    val descriptor: MetricDescriptor = TestKit.descriptor("top",false,false)
    def represent(
      r: TestRecord
    ): TestRecord =
      r
    def prepare(
      c: Cohort[TestRecord]
    ): Prepared = { prepares.incrementAndGet(); TestKit.Prepared(c.ids) }
    def defaultPreset(
      q: TestRecord
    ): String =
      "score"
    def queryFeatures(
      q: TestRecord,
      r: MetricRequest
    ): QueryDescription =
      QueryDescription(Vector.empty,Nil,None)
    def score(
      c: Cohort[TestRecord],
      p: Prepared,
      q: TestRecord,
      r: MetricRequest
    ): Either[SimilarityError,MetricResult] = {
      scores.incrementAndGet()
      Right(MetricResult(
        p.ids.filter(r.eligible)
          .take(r.limit)
          .map(id => CandidateScore(id,"yes",Vector.empty,Some(0.9),Some(explanation))),
        Nil
      ))
    }
  }
  def request(
    metric: String = "weighted"
  ): SearchRequest =
    SearchRequest(
      Validation.Contract,
      UseCase.MTB,
      "q",
      Some(metric),
      Some("score"),
      Map.empty,
      Some(Map.empty),
      None,
      None
    )
  def engine(
    metrics: SimilarityMetric[TestRecord]*
  ): SimilarityEngine[TestRecord,TestRecord] =
    new SimilarityEngine(new Adapter,metrics,metrics.head
      .descriptor.id,Limits())
  class Source
  (
    val engine: SimilarityEngine[TestRecord,TestRecord],
    initial: IndexedSeq[TestRecord] = records
  ) extends CohortSource[EngineEntry[TestRecord]]
  {
    private val entries = new AtomicReference[Option[(Long,IndexedSeq[EngineEntry[TestRecord]])]](
      Some(1L -> initial.map(engine.entry))
    )
    def current: Option[(Long,IndexedSeq[EngineEntry[TestRecord]])] =
      entries.get()
    def current_=(value: Option[(Long,IndexedSeq[EngineEntry[TestRecord]])]): Unit =
      entries.set(value)
    def snapshot: Option[(Long,IndexedSeq[EngineEntry[TestRecord]])] =
      current
  }
}

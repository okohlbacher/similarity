package de.dnpm.dip.similarity.itsupport


import de.dnpm.dip.similarity.core._
import play.api.libs.json.JsNumber
import scala.collection.immutable.{
  SeqMap,
  SortedSet
}


class ToyGeneJaccard[R]
(
  genes: R => Set[String]
)
extends Unprepared[R]
{
  type Repr = Set[String]


  // The smallest positive value makes SOME mean strictly above zero.
  override val thresholdLabeler: Option[ThresholdLabeler] = Some(
    ThresholdLabeler(Vector("GOOD" -> 0.5,"SOME" -> Double.MinPositiveValue,"NONE" -> 0.0))
  )


  val descriptor: MetricDescriptor = MetricDescriptor(
    "toy-gene-jaccard",
    "0.1.0",
    "Gen-Überlappung (Test)",
    "Testmetrik: Jaccard-Index der Gene von Indexpatient und Kandidat, potenziert mit dem Exponenten.",
    true,
    Vector(Modality("genes","Gene","dna")),
    ModalityScale(ScaleKind.UNIT_INTERVAL,Some("Jaccard-Index J von 0 bis 1")),
    Vector(
      ParameterSpec(
        "jaccard.exponent",
        "NUMBER",
        Some("genes"),
        "Exponent",
        None,
        None,
        None,
        false,
        Some(0.5),
        Some(2.0),
        Some(0.5),
        JsNumber(1),
        Visibility.USER,
        None
      )
    ),
    Vector.empty,
    Vector(Preset("STANDARD","Standard",SortMode.SCORE,SeqMap.empty,false)),
    Vector(
      Label("GOOD",2,"deutlich","",LabelTone.HIGH),
      Label("SOME",1,"etwas","",LabelTone.LOW),
      Label("NONE",0,"keine","",LabelTone.NONE)
    ),
    2,
    "SOME",
    Aggregation("METRIC_TOTAL",None,None,Vector.empty),
    FeatureStateSpec(Vector.empty,0),
    SeqMap.empty
  )


  def represent(
    record: R
  ): Repr = {
    SortedSet.from(genes(record))(Scoring.codePointOrdering)
  }


  def defaultPreset(
    query: Repr
  ): String =
    "STANDARD"


  def queryFeatures(
    query: Repr,
    request: MetricRequest
  ): QueryDescription = QueryDescription(
    ToyGenes.ordered(query).map(g => QueryFeature(s"gene:$g",Some("genes"),g,None,true,false,None)),
    ToyGenes.warnings(query),
    Some(
      "J = gemeinsame Gene / alle Gene; Gesamtwert = J hoch Exponent. deutlich: ab 0,5; etwas: über 0; keine: 0."
    )
  )


  def score(
    cohort: Cohort[Repr],
    prepared: Unit,
    query: Repr,
    request: MetricRequest
  ): Either[SimilarityError,MetricResult] = {
    val exponent   = request.parameters("jaccard.exponent").as[Double]
    val candidates = cohort.ids.zip(cohort.members).collect {
      case (id,candidate) if request.eligible(id) =>
        val union = query.union(candidate)
        val j     = Option.when(union.nonEmpty)(query.intersect(candidate).size.toDouble / union.size.toDouble)
        val total = j.fold(0.0)(math.pow(_,exponent))
        val notes =
          if (query.isEmpty)
            Vector(Note("NO_QUERY_DATA","Keine Gene beim Indexpatienten.",NoteTone.INFO,false,None))
          else if (candidate.isEmpty)
            Vector(Note("NO_CANDIDATE_DATA","Keine Gene beim Kandidaten.",NoteTone.INFO,false,None))
          else Vector.empty
        val matches = ToyGenes.shared(query.intersect(candidate)) ++
          ToyGenes
            .ordered(query.diff(candidate))
            .map(g => Match(Some(ToyGenes.ref(g)),None,None,None,false,None)) ++
          ToyGenes
            .ordered(candidate.diff(query))
            .map(g => Match(None,Some(ToyGenes.ref(g)),None,None,false,None))
        CandidateScore(
          id,
          thresholdLabeler.get.label(total),
          Vector(
            ModalityScore("genes",j,union.nonEmpty,0,Explanation(matches,Vector.empty,notes,None))
          ),
          Some(total),
          None
        )
    }
    Right(MetricResult(candidates,ToyGenes.warnings(query)))
  }

}

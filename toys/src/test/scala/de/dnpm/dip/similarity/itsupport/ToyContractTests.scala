package de.dnpm.dip.similarity.itsupport


import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import play.api.libs.json._


class ToyContractTests
extends AnyFlatSpec
{
  private val metric = new ToyGeneJaccard[Set[String]](identity)


  private def resource(
    name: String,
    directory: String = "contract-examples"
  ): JsValue = {
    val in = getClass.getResourceAsStream(s"/$directory/$name")
    try Json.parse(in)
    finally in.close()
  }


  private def request(
    e: Double = 1
  ): MetricRequest =
    MetricRequest(Map("jaccard.exponent" -> JsNumber(e)),Map.empty,50,"NONE",_ != "Q")


  private def score(
    q: Set[String],
    p: Set[String],
    e: Double = 1
  ): CandidateScore =
    metric.score(Cohort(1L,Vector("Q","P"),Vector(q,p)),(),q,request(e)).toOption.get.candidates.head


  "ToyContract" must "descriptor JSON equals the binding example's second descriptor" in {
    Json.toJson(metric.descriptor) mustBe ((resource("mtb-config.json") \ "metrics")(1))
    (metric.descriptor.resources.isEmpty) mustBe true
    metric.defaultPreset(Set.empty) mustBe ("STANDARD")
    (metric.defaultFeatureStates(Set.empty,"STANDARD").isEmpty) mustBe true
  }


  "ToyContract" must "J, powered total, thresholds and exhaustive eligibility" in {
    val q = Set("A","B")
    (score(q,Set("A")).modalities.head.s.contains(0.5)) mustBe true
    score(q,Set("A")).label mustBe ("GOOD")
    (score(q,Set("A"),2).total.contains(0.25)) mustBe true
    score(q,Set("A"),2).label mustBe ("SOME")
    (score(q,Set("A"),0.5).total.contains(math.sqrt(0.5))) mustBe true
    score(q,Set("C")).label mustBe ("NONE")
    metric.thresholdLabeler.get.label(Double.MinPositiveValue) mustBe ("SOME")
    metric.thresholdLabeler.get.label(0.5 - 1e-12) mustBe ("SOME")
    metric.thresholdLabeler.get.label(0.5) mustBe ("GOOD")
  }


  "ToyContract" must "empty cases, warnings and note precedence follow the contract" in {
    val both = score(Set.empty,Set.empty)
    (both.total.contains(0.0) && both.label == "NONE") mustBe true
    (both.modalities.head.s.isEmpty && !both.modalities.head.assessable) mustBe true
    both.modalities.head.explanation.notes mustBe (Vector(
      Note("NO_QUERY_DATA","Keine Gene beim Indexpatienten.",NoteTone.INFO,false,None)
    ))
    Vector(Set.empty[String] -> Set("A"),Set("A") -> Set.empty[String]).foreach {
      case (q,p) =>
        val m = score(q,p).modalities.head
        (m.s.contains(0.0) && m.assessable) mustBe true
        m.explanation.notes.head.code mustBe ((if (q.isEmpty) "NO_QUERY_DATA" else "NO_CANDIDATE_DATA"))
    }
    val query = metric.queryFeatures(Set.empty,request())
    query.warnings mustBe (List(Warning("NO_GENES","Der Indexpatient hat keine Gene.",Nil)))
    (query.labelLegend.contains(
      "J = gemeinsame Gene / alle Gene; Gesamtwert = J hoch Exponent. deutlich: ab 0,5; etwas: über 0; keine: 0."
    )) mustBe true
  }


  "ToyContract" must "query features and explanation match binding result and preserve group order" in {
    val q            = Set("TP53","KRAS")
    val row          = score(q,Set("STK11","KRAS","ATM"))
    val example      = resource("mtb-search-result-toy.json").as[SearchResult]
    val expectedRows = resource("mtb-search-result-toy.json","expected").as[Vector[Row]]
    Json.toJson(row.modalities.head.explanation) mustBe (Json.toJson(
      expectedRows.head.modalities.head.explanation
    ))
    RowItems.of(row.modalities.head.explanation) mustBe (example.results.head.modalities.head.rowItems)
    (row.explanation.isEmpty) mustBe true
    (row.total.contains(0.25)) mustBe true
    val features = metric.queryFeatures(q,request()).features
    features.map(_.display) mustBe (Vector("KRAS","TP53"))
    (features.forall(f =>
      f.active && !f.settable && f.modality.contains("genes") && f.group.isEmpty && f.extra.isEmpty
    )) mustBe true
    val supplementary = "\uD800\uDC00"
    metric.queryFeatures(Set(supplementary,"\uE000"),request()).features.map(_.display) mustBe (Vector(
      "\uE000",
      supplementary
    ))
  }


  "ToyContract" must "opaque inverted index preserves member order and returns eligible top k with candidate explanation" in {
    val m      = new ToyOpaqueTopK[Set[String]](identity)
    val cohort = Cohort(
      1L,
      Vector("A","B","D","Q","Z"),
      Vector(Set("X"),Set("X","Y"),Set("DISJOINT"),Set("X","Y"),Set("Y"))
    )
    val prepared = m.prepare(cohort)
    prepared mustBe (Map("X" -> Vector(0,1,3),"Y" -> Vector(1,3,4),"DISJOINT" -> Vector(2)))
    val all = m.score(cohort,prepared,Set("X","Y"),request()).toOption.get
    all.candidates.map(_.patientId) mustBe (Vector("B","A","Z"))
    (!all.candidates.exists(_.patientId == "D")) mustBe true
    val result = m.score(cohort,prepared,Set("X","Y"),request().copy(limit = 2)).toOption.get
    result.candidates.map(_.patientId) mustBe (Vector("B","A"))
    result.candidates.map(_.total) mustBe (Vector(Some(1),Some(0.5)))
    (result.candidates.forall(c =>
      c.modalities.isEmpty && c.explanation.exists(_.matches.forall(_.inRow))
    )) mustBe true
    val empty = m.score(cohort,prepared,Set.empty,request()).toOption.get
    (empty.candidates.isEmpty && empty.warnings.head.code == "NO_GENES") mustBe true
    (!m.descriptor.exhaustive && m.descriptor.modalityScale.kind == ScaleKind.NONE) mustBe true
    (m.descriptor.version == "0.1.0" && m.descriptor.resources.isEmpty) mustBe true
  }

}

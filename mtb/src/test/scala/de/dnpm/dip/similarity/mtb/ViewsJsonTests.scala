package de.dnpm.dip.similarity.mtb


import de.dnpm.dip.model.Id
import org.scalatest.Assertion
import de.dnpm.dip.similarity.core._
import java.util.ServiceLoader
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import play.api.libs.json._
import scala.jdk.CollectionConverters._

class ViewsJsonTests extends AnyFlatSpec
{
  import TestRecords._
  private val metric = new MTBSimilarityMetric(MTBResources.load())
  private val query = build(
    "MTB-Q1",
    "C34.1",
    62,
    "female",
    Seq(("SNV","KRAS","G12C"),("SNV","TP53","R273H")),
    Map("tmb" -> "high","msi" -> "stable")
  )
  "MTB JSON" must "retain typed optional recorded sex and ECOG displays" in {
    val representation = metric.represent(query)
    (representation.sexDisplay.contains("Weiblich")) mustBe true
    (representation.ecogDisplay.isEmpty) mustBe true
    val changed = representation.copy(
      ecog = Some(2),
      sexDisplay = Some("Recorded sex"),
      ecogDisplay = Some("Recorded ECOG")
    )
    val values = Validation.complete(
      metric.descriptor,
      Nil,
      Some("GENE_PATHWAY"),
      Map("clinical.ecog" -> JsBoolean(true))
    )
    val request = MetricRequest(values,Map.empty,200,"NONE",_ => true)
    val features = metric.queryFeatures(changed,request).features.map(f => f.id -> f.display).toMap
    (features("clin:sex") == "Recorded sex" && features("clin:ecog") == "Recorded ECOG") mustBe true
    val fallback =
      metric
        .queryFeatures(changed.copy(sexDisplay = None,ecogDisplay = None),request)
        .features
        .map(f => f.id -> f.display)
        .toMap
    (fallback("clin:sex") == "female" && fallback("clin:ecog") == "2") mustBe true
    GeneEntry(Nil,List("T790M")).resistance mustBe List("T790M")
  }
  "MTB JSON" must "load the registered provider and select the default metric" in {
    (ServiceLoader
      .load(classOf[SimilarityMetricProvider[_]])
      .iterator()
      .asScala
      .exists(_.isInstanceOf[MTBSimilarityMetricProviderImpl])) mustBe true
    val keys = Vector("dnpm.dip.similarity.mtb.metrics","dnpm.dip.similarity.mtb.metric.default")
    val old = keys.map(key => key -> sys.props.get(key))
    try {
      keys.foreach(key => {
        sys.props.remove(key).foreach(_ => ())
      })
      SimilarityEngine.load(new MTBAdapter).metricIds mustBe Vector("dip-mtb-v0")
    } finally old.foreach { case (key,expectedElement) =>
        expectedElement.foreach(actualItem => {
          sys.props.update(key,actualItem)
        })
      }
  }
  "MTB JSON" must "match all default-metric configuration and index-patient contract members" in {
    val service = TestRecords.service(Vector(query),metric)
    val config = Json.toJson(service.config)
    val expectedConfig = resource("/contract-examples/mtb-config.json")
    Seq("contract","useCase","defaultMetric","filters","filterConstraints","limits").foreach(key =>
      (config \ key).get mustBe (expectedConfig \ key).get
    )
    val descriptorJson = (config \ "metrics").as[Vector[JsValue]].head
    descriptorJson mustBe (expectedConfig \ "metrics").as[Vector[JsValue]].head
    descriptorJson.as[MetricDescriptor] mustBe metric.descriptor
    val view = service.indexPatient("MTB-Q1",None,"test").toOption.get
    val expectedView = resource("/contract-examples/mtb-index-patient.json")
    Json.toJson(view) mustBe expectedView
    view.resources.keys.toVector mustBe Vector("roleTable","icd10Blocks","hgnc")
    view.request.parameters.keys.toVector mustBe metric.descriptor.parameters.map(_.id)
    view.queryFeatures.map(_.id) mustBe
      Vector("ent","mol:KRAS|SNV|G12C","mol:TP53|SNV|R273H","bio:msi","bio:tmb","clin:age","clin:sex")
  }
  "MTB JSON" must "round-trip summaries, overview and modality details with explicit nulls" in {
    val entry = new MTBAdapter().entry(query)
    val summary = Json.toJson(entry.summary)
    summary.as[MTBSummary] mustBe entry.summary
    ((summary \ "ageBand").get == JsNull && (summary \ "lastRecommendation").get == JsNull) mustBe true
    val overview = new MTBAdapter().overview(Vector(entry))
    Json.toJson(overview.as[MTBOverview]) mustBe overview
    val similarityService = service(Vector(query,query.copy(patient = query.patient.copy(id = Id("P")))),metric)
    val result = similarityService.search(request("MTB-Q1"),"test").toOption.get
    val extras = MetricLaws
      .explainedRows(similarityService,request("MTB-Q1"),result)
      .head
      .modalities
      .map(_.explanation.extra.get)
    Json.toJson(extras(0).as[MTBEntityDetail]) mustBe extras(0)
    Json.toJson(extras(1).as[MTBMolecularDetail]) mustBe extras(1)
    Json.toJson(extras(2).as[MTBBiomarkerDetail]) mustBe extras(2)
    Json.toJson(extras(3).as[MTBTherapyDetail]) mustBe extras(3)
    Json.toJson(extras(4).as[MTBClinicalDetail]) mustBe extras(4)
    extras.map(actualItem => (actualItem \ "type").as[String]) mustBe
      Vector("mtb-entity","mtb-molecular","mtb-biomarker","mtb-therapy","mtb-clinical")
    val readers: Vector[Reads[_]] = Vector(
      MTBEntityDetail.format,
      MTBMolecularDetail.format,
      MTBBiomarkerDetail.format,
      MTBTherapyDetail.format,
      MTBClinicalDetail.format
    )
    extras
      .zip(readers)
      .foreach { case (extra,reads) =>
        (reads.reads(extra - "type").isError) mustBe true
        (reads.reads(extra ++ Json.obj("type" -> "unknown")).isError) mustBe true
        (reads.reads(extra ++ Json.obj("type" -> JsNull)).isError) mustBe true
        (Json.stringify(extra).startsWith("{\"type\":")) mustBe true
      }
    Json.toJson(result).as[SearchResult] mustBe result
  }
  "MTB JSON" must "match the published search rows, explanations, summaries and overview" in {
    val p1 = build(
      "MTB-P1",
      "C34.3",
      58,
      "female",
      Seq(("SNV","KRAS","G12C"),("SNV","STK11","Q37*"),("VUS","ATM","V2424G")),
      Map("tmb" -> "high","msi" -> "stable"),
      Seq("L01XX73"),
      entityDisplay = Some("Bösartige Neubildung: Unterlappen (-Bronchus)"),
      drugDisplays = Map("L01XX73" -> "Sotorasib"),
      recommendation = Some(LastRecommendation("2025-03-10",Vector(Coded("L01XX73","Sotorasib")),Some("m1A"))),
      response = Some(BestResponse(Coded("PR","Partial Response"),"2025-07-02"))
    )
    val p8 = build(
      "MTB-P8",
      "C34.2",
      80,
      "female",
      hasReport = false,
      entityDisplay = Some("Bösartige Neubildung: Mittellappen (-Bronchus) der Lunge")
    )
    val searchRequest = resource("/contract-examples/mtb-search-request.json").as[SearchRequest]
    val similarityService = service(Vector(query,p1,p8),metric)
    val result = similarityService.search(searchRequest,"test").toOption.get
    val actual = Json.toJson(result)
    val explained = MetricLaws.explainedRows(similarityService,searchRequest,result)
    val expectedResult = resource("/contract-examples/mtb-search-result.json")
    // Expected resources hold full explanations of the contract-example rows.
    val expectedExplained = resource("/expected/mtb-search-result.json").as[Vector[Row]]
    val expectedExplanation = resource("/contract-examples/mtb-explanation-result.json")
    // Keep every text/member exact while allowing fractional numeric representations within 1e-9.
    def equal(
      actualValue: JsValue,
      expectedValue: JsValue
    ): Assertion =
      (actualValue,expectedValue) match {
        case (JsNumber(actualItem),JsNumber(expectedItem)) =>
          ((actualItem - expectedItem).abs <= BigDecimal("0.000000001")) mustBe true
        case (actualItem: JsObject,expectedItem: JsObject) =>
          actualItem.keys mustBe expectedItem.keys
          expectedItem
            .fields
            .foreach { case (key,value) =>
              withClue(key + ": ") {
                equal(actualItem(key),value)
              }
            }
          succeed
        case (JsArray(actualItem),JsArray(expectedItem)) =>
          actualItem.size mustBe expectedItem.size
          actualItem
            .zip(expectedItem)
            .foreach { case (actualElement,expectedElement) =>
              equal(actualElement,expectedElement)
            }
          succeed
        case _ =>
          actualValue mustBe expectedValue
      }
    val rows = (actual \ "results").as[Vector[JsObject]]
    val expectedRows = (expectedResult \ "results").as[Vector[JsObject]]
    rows.map(_("patientId")) mustBe expectedRows.map(_("patientId"))
    rows
      .zip(expectedRows)
      .foreach { case (actualValue,expectedValue) =>
        equal(actualValue("summary"),expectedValue("summary"))
        equal(actualValue("label"),expectedValue("label"))
        equal(actualValue("rowItems"),expectedValue("rowItems"))
        val actualModalities = actualValue("modalities").as[Vector[JsObject]]
        val expectedModalities = expectedValue("modalities").as[Vector[JsObject]]
        actualModalities.size mustBe expectedModalities.size
        actualModalities
          .zip(expectedModalities)
          .foreach { case (actualItem,expectedItem) =>
            Seq("modality","rowItems","s","assessable").foreach(key =>
              equal(actualItem(key),expectedItem(key))
            )
          }
      }
    explained
      .zip(expectedExplained)
      .foreach { case (actualValue,expectedValue) =>
        equal(Json.toJson(actualValue.explanation),Json.toJson(expectedValue.explanation))
        equal(
          Json.toJson(actualValue.modalities.map(_.explanation)),
          Json.toJson(expectedValue.modalities.map(_.explanation))
        )
      }
    equal(
      Json.toJson(explained.head.modalities.map(_.explanation)),
      Json.toJson(expectedExplanation.as[ExplanationResult].row.modalities.map(_.explanation))
    )
    Seq("overview","queryFeatures","queryAssessable","labelLegend","warnings","request").foreach(key =>
      withClue(key + ": ") {
        equal((actual \ key).get,(expectedResult \ key).get)
      }
    )
  }
}

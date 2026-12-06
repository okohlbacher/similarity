package de.dnpm.dip.similarity.mtb


import java.util.regex.PatternSyntaxException
import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import play.api.libs.json._

class DisplayAndResourceTests extends AnyFlatSpec
{
  import TestRecords._

  "RECIST summaries" must "translate every model code and NYA while retaining unknown displays" in {
    val displays = Map(
      "CR" -> "komplette Remission",
      "PR" -> "partielle Remission",
      "MR" -> "geringes Ansprechen",
      "SD" -> "stabile Erkrankung",
      "PD" -> "progrediente Erkrankung",
      "NA" -> "nicht auswertbar",
      "NYA" -> "noch nicht auswertbar"
    )
    de.dnpm.dip.mtb.model.RECIST.values.map(_.toString).toSet.subsetOf(displays.keySet) must be(true)
    displays.foreach { case (code,display) =>
      MTBSummaries.responseDisplay(Coded(code,"Recorded display")) must be(Coded(code,display))
    }
    MTBSummaries.responseDisplay(Coded("future","Recorded display")) must be(Coded("future","Recorded display"))
  }

  private val resources = MTBResources.load()
  private val metric = new MTBSimilarityMetric(resources)
  private def metricRequest(
    parameters: Map[String,JsValue] = Map.empty
  ): MetricRequest =
    MetricRequest(
      Validation.complete(metric.descriptor,Nil,Some("BALANCED"),parameters),
      Map.empty,
      200,
      "NONE",
      _ => true
    )

  "MSI query features" must "preserve each derived display without changing case" in {
    Seq(
      "stable" -> "MSI Stabil",
      "msi-low" -> "MSI-low",
      "msi-high" -> "MSI Instabil",
      "mmr-deficient" -> "MSI Instabil",
      "mmr-proficient" -> "MSI Stabil"
    ).foreach { case (code,expected) =>
      val query = metric.represent(build("query","C34.1",40,"female",biomarkers = Map("msi" -> code)))
      metric.queryFeatures(query,metricRequest()).features.find(_.id == "bio:msi").get.display must be(expected)
    }
  }

  "Therapy label reasons" must "include the recorded drug display at both granularities" in {
    val query = metric.represent(
      build(
        "query",
        "C34.1",
        40,
        "female",
        drugs = Seq("L01FD01","L01FD02","L01FD04"),
        drugDisplays = Map(
          "L01FD01" -> "Trastuzumab",
          "L01FD02" -> "Ignored therapy",
          "L01FD04" -> "Active therapy"
        )
      )
    )
    Seq("EXACT" -> "L01FD01","ATC4" -> "L01FD03").foreach { case (granularity,drug) =>
      val candidate = metric.represent(build("candidate","C61",80,"male",drugs = Seq(drug)))
      val request = metricRequest(Map("therapy.granularity" -> JsString(granularity))).copy(featureStates =
        Map("ther:L01FD02" -> FeatureState.IGNORE)
      )
      val row =
        metric
          .score(Cohort(1L,Vector("candidate"),Vector(candidate)),(),query,request)
          .toOption
          .get
          .candidates
          .head
      row.label must be("LOW")
      val expected =
        "Gemeinsame Therapie Trastuzumab (L01FD01)" +
          (if (granularity == "ATC4")
             "; Active therapy (L01FD04)"
           else
             "")
      row.explanation.get.notes.find(_.code == "LABEL_REASON").get.text must be(expected)
      metric
        .explain(Cohort(1L,Vector("candidate"),Vector(candidate)),(),query,request,Vector(0))
        .toOption
        .get
        .head
        .explanation must be(row.explanation)
    }
  }

  "Loss-of-function groups" must "honour configured CNV types" in {
    val loss = build("query","C34.1",40,"female",Seq(("LOSS","TP53","")))
    metric.represent(loss).molecular.head.alleleGroup must be(Some("TP53_LOF"))
    val changed = resources.copy(roleTable =
      resources.roleTable.copy(lofRule = resources.roleTable.lofRule.copy(cnvTypes = List("high-level-gain")))
    )
    new MTBSimilarityMetric(changed).represent(loss).molecular.head.alleleGroup must be(None)
    val gene = changed.roleTable.genes("TP53")
    val gainGene = gene.copy(alleleGroups = gene.alleleGroups.map(_.copy(kinds = List("CNV_AMP"))))
    val gainResources = changed.copy(roleTable =
      changed.roleTable.copy(genes = changed.roleTable.genes.updated("TP53",gainGene))
    )
    Extraction.feature("TP53",MolecularKind.CNV_AMP,"high-level-gain",gainResources).alleleGroup must
      be(Some("TP53_LOF"))
  }
  "Resource loading" must "reject invalid patterns before any record is extracted" in {
    val table = resource("/mtb-role-table-v0.json").as[JsObject]
    val genes = obj(table,"genes")
    val gene = obj(genes,"KRAS")
    val groups = (gene \ "alleleGroups").as[Vector[JsObject]]
    val invalidTables = Seq(
      table ++ Json.obj("lofRule" -> (obj(table,"lofRule") ++ Json.obj("proteinRegex" -> "["))),
      table ++ Json.obj("lofRule" -> (obj(table,"lofRule") ++ Json.obj("cdnaRegex" -> "["))),
      table ++
        Json.obj(
          "genes" ->
            (genes ++
              Json.obj(
                "KRAS" ->
                  (gene ++
                    Json.obj("alleleGroups" -> ((groups.head ++ Json.obj("proteinRegex" -> "[")) +: groups.tail)))
              ))
        ),
      table ++
        Json.obj(
          "genes" ->
            (genes ++
              Json.obj(
                "KRAS" ->
                  (gene ++
                    Json.obj("alleleGroups" -> ((groups.head ++ Json.obj("cdnaRegex" -> "[")) +: groups.tail)))
              ))
        )
    )
    invalidTables.foreach { invalid =>
      intercept[PatternSyntaxException] {
        MTBResources.load { path =>
          if (path.endsWith(".json"))
            Json.stringify(invalid)
          else
            "from\tto\tlabel\nC00\tC97\tNeoplasms"
        }
      }
    }
  }

  it must "default omitted flags and resistance while accepting curator metadata" in {
    val table = resource("/mtb-role-table-v0.json").as[JsObject]
    val group = Json.obj("id" -> "test","kinds" -> Json.arr("SNV"),"label" -> "Curator text")
    def load(
      groups: JsArray
    ): MTBResources =
      MTBResources.load { path =>
        if (path.endsWith(".json"))
          Json.stringify(
            table ++ Json.obj("genes" -> Json.obj("TEST" -> Json.obj("role" -> "driver","alleleGroups" -> groups)))
          )
        else
          "from\tto\tlabel\nC00\tC97\tCurator text"
      }
    val defaulted = load(Json.arr(group)).roleTable.genes("TEST")
    defaulted.resistance must be(Nil)
    defaulted.alleleGroups.head.lof must be(false)
    load(Json.arr(group ++ Json.obj("lof" -> true))).roleTable.genes("TEST").alleleGroups.head.lof must be(true)
  }

  "Biomarker displays" must "retain record text and compare codes independently of displays" in {
    val base = Json.toJsObject(
      build("query","C34.1",40,"female",biomarkers = Map("tmb" -> "high","hrd" -> "high"))
    )
    val report = first(base,"ngsReports")
    val results = obj(report,"results")
    def representation(
      tmbDisplay: Option[String],
      hrdDisplay: Option[String]
    ): MTBRepr = {
      def interpretation(
        key: String,
        display: Option[String]
      ): JsObject =
        obj(results,key) ++
          Json.obj(
            "interpretation" ->
              ((obj(obj(results,key),"interpretation") - "display") ++
                display.fold(Json.obj())(text => Json.obj("display" -> text)))
          )
      metric.represent(
        (
          base ++
            Json.obj(
              "ngsReports" ->
                Json.arr(
                  report ++
                    Json.obj(
                      "results" ->
                        (results ++
                          Json.obj(
                            "tmb" -> interpretation("tmb",tmbDisplay),
                            "hrdScore" -> interpretation("hrdScore",hrdDisplay)
                          ))
                    )
                )
            )
        ).as[MTBPatientRecord]
      )
    }
    val query = representation(Some("  Recorded TMB HIGH  "),Some("Recorded HRD High"))
    val candidate = representation(Some("Other TMB wording"),Some("Other HRD wording"))
    val request = metricRequest()
    val features = metric.queryFeatures(query,request).features.map(f => f.id -> f.display).toMap
    features("bio:tmb") must be("TMB Recorded TMB HIGH")
    features("bio:hrd") must be("HRD Recorded HRD High")
    val row =
      metric
        .score(Cohort(1L,Vector("candidate"),Vector(candidate)),(),query,request)
        .toOption
        .get
        .candidates
        .head
    val facts = row.modalities.find(_.modality == "biomarker").get.explanation.facts
    facts.find(_.key == "tmb").get.query.get.display must be("Recorded TMB HIGH")
    facts.find(_.key == "hrd").get.candidate.get.display must be("Other HRD wording")
    row.modalities.find(_.modality == "biomarker").get.s must be(Some(1.0))
    representation(None,Some("  ")).biomarkerCodes.values.map(_.display).toSet must be(Set("Hoch"))
  }

  "Biomarker display fallback" must "use model texts before unknown codes for both interpretations" in {
    Seq("tmb","hrd").foreach { key =>
      Seq("low" -> "Niedrig","intermediate" -> "Mittel","high" -> "Hoch","unknown" -> "unknown").foreach {
        case (code,expected) =>
          Seq(None,Some("  ")).foreach { display =>
            MTBScoring.biomarker(key,code,display) must be(Coded(code,expected))
          }
          MTBScoring.biomarker(key,code,Some(" Recorded text ")) must be(Coded(code,"Recorded text"))
          MTBScoring.biomarker(key,code,Some(code)) must be(Coded(code,code))
      }
    }
  }
}

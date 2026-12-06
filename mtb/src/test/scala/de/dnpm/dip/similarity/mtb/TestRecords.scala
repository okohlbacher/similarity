package de.dnpm.dip.similarity.mtb


import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.similarity.core._
import play.api.libs.json._

private[mtb] object TestRecords
{
  def resource(
    path: String
  ): JsValue = {
    val in = getClass.getResourceAsStream(path)
    require(in != null,path)
    try Json.parse(in)
    finally in.close()
  }
  lazy val template: JsObject = resource("/generated-template.json").as[JsObject]
  implicit class RemoveFields(
    private val json: JsObject) {
    def --(
      keys: Seq[String]
    ): JsObject =
      keys.foldLeft(json)(_ - _)
  }
  def obj(
    json: JsValue,
    key: String
  ): JsObject =
    (json \ key).as[JsObject]
  def first(
    json: JsValue,
    key: String
  ): JsObject =
    (json \ key).as[Vector[JsObject]].head
  def coding(
    code: String,
    display: String = "",
    system: String = "https://www.genenames.org/"
  ): JsObject =
    Json.obj(
      "code" -> code,
      "display" ->
        (if (display.isEmpty)
           code
         else
           display),
      "system" -> system
    )
  def build(
    id: String,
    entity: String,
    age: Int,
    sex: String,
    variants: Seq[(String,String,String)] = Nil,
    biomarkers: Map[String,String] = Map.empty,
    drugs: Seq[String] = Nil,
    hasReport: Boolean = true,
    entityDisplay: Option[String] = None,
    drugDisplays: Map[String,String] = Map.empty,
    recommendation: Option[LastRecommendation] = None,
    response: Option[BestResponse] = None
  ): MTBPatientRecord = {
    val report = first(template,"ngsReports")
    val results = obj(report,"results")
    val snvTemplate = first(results,"simpleVariants")
    val cnvTemplate = first(results,"copyNumberVariants")
    val fusionTemplate = first(results,"rnaFusions")
    val snvs = variants.collect {
      case (kind,gene,allele) if kind == "SNV" || kind == "VUS" =>
        snvTemplate ++
          Json.obj(
            "gene" -> coding(gene),
            "proteinChange" -> ("p." + allele),
            "interpretation" ->
              coding(
                if (kind == "VUS")
                  "3"
                else
                  "5",
                system = "https://www.ncbi.nlm.nih.gov/clinvar"
              )
          )
    }
    val cnvs = variants.collect {
      case (kind,genes,_) if kind == "AMP" || kind == "LOSS" || kind == "GAIN" =>
        cnvTemplate ++
          Json.obj(
            "reportedAffectedGenes" -> genes.split(",").toVector.map(gene => coding(gene)),
            "type" ->
              coding(
                if (kind == "AMP")
                  "high-level-gain"
                else if (kind == "LOSS")
                  "loss"
                else
                  "low-level-gain",
                system = "dnpm-dip/mtb/ngs-report/cnv/type"
              )
          )
    }
    val fusions = variants.collect { case ("FUSION",firstGene,secondGene) =>
      fusionTemplate ++
        Json.obj(
          "fusionPartner5prime" ->
            (obj(fusionTemplate,"fusionPartner5prime") ++ Json.obj("gene" -> coding(firstGene))),
          "fusionPartner3prime" ->
            (obj(fusionTemplate,"fusionPartner3prime") ++ Json.obj("gene" -> coding(secondGene)))
        )
    }
    val baseResults =
      results -- Seq("tmb","hrdScore","simpleVariants","copyNumberVariants","dnaFusions","rnaFusions") ++
        Json.obj("simpleVariants" -> snvs,"copyNumberVariants" -> cnvs,"rnaFusions" -> fusions)
    val newResults =
      Seq("tmb","hrd").foldLeft(baseResults) {
        (current,
          key
        ) =>
          biomarkers
            .get(key)
            .fold(current) { value =>
              val resultKey =
                if (key == "tmb")
                  key
                else
                  "hrdScore"
              val interpretation =
                coding(
                  value,
                  system =
                    if (key == "tmb")
                      "dnpm-dip/mtb/ngs/tmb/interpretation"
                    else
                      "dnpm-dip/mtb/ngs/hrd-score/interpretation"
                ) - "display"
              current ++
                Json.obj(resultKey -> (obj(results,resultKey) ++ Json.obj("interpretation" -> interpretation)))
            }
      }
    val diagnosis =
      first(template,"diagnoses") ++
        Json.obj(
          "recordedOn" -> "2020-06-15",
          "code" ->
            coding(
              entity,
              entityDisplay.getOrElse(
                if (entity == "C34.1")
                  "Bösartige Neubildung: Oberlappen (-Bronchus)"
                else
                  entity
              ),
              "http://fhir.de/CodeSystem/bfarm/icd-10-gm"
            )
        )
    val patient =
      obj(template,"patient") -- Seq("dateOfDeath","age","vitalStatus") ++
        Json.obj(
          "id" -> id,
          "birthDate" -> f"${2020 - age}%04d-06",
          "gender" ->
            coding(
              sex,
              if (sex == "female")
                "Weiblich"
              else
                "Männlich",
              "Gender"
            )
        )
    val medication = drugs.map(drug =>
      coding(drug,drugDisplays.getOrElse(drug,drug),"http://fhir.de/CodeSystem/bfarm/atc")
    )
    val therapy = first(template,"guidelineTherapies") ++ Json.obj("medication" -> medication)
    val carePlans = recommendation
      .toVector
      .map { rec =>
        val recTemplate = (template \ "carePlans")
          .as[Vector[JsObject]]
          .flatMap(carePlan =>
            (carePlan \ "medicationRecommendations").asOpt[Vector[JsObject]].getOrElse(Vector.empty)
          )
          .head
        val value =
          recTemplate ++
            Json.obj(
              "id" -> "example-recommendation",
              "issuedOn" -> rec.issuedOn,
              "medication" ->
                rec
                  .medications
                  .map(drug => coding(drug.code,drug.display,"http://fhir.de/CodeSystem/bfarm/atc")),
              "levelOfEvidence" ->
                rec
                  .levelOfEvidence
                  .map(level => Json.obj("grading" -> coding(level,system = "dnpm-dip/mtb/level-of-evidence")))
            )
        first(template,"carePlans") ++ Json.obj("medicationRecommendations" -> Json.arr(value))
      }
    val systemic = recommendation
      .toVector
      .map { _ =>
        val history = first(template,"systemicTherapies")
        history ++
          Json.obj(
            "history" ->
              Json.arr(
                first(history,"history") ++
                  Json.obj(
                    "basedOn" ->
                      Json.obj("id" -> "example-recommendation","type" -> "MTBMedicationRecommendation"),
                    "medication" -> medication
                  )
              )
          )
      }
    val responses = response
      .toVector
      .map(response =>
        first(template,"responses") ++
          Json.obj(
            "effectiveDate" -> response.date,
            "value" -> coding(response.response.code,response.response.display,"RECIST")
          )
      )
    val msi = biomarkers
      .get("msi")
      .toVector
      .map { value =>
        first(template,"msiFindings") ++
          Json.obj("interpretation" -> coding(value,system = "dnpm-dip/mtb/msi/interpretation"))
      }
    (
      template --
        Seq(
          "performanceStatus",
          "carePlans",
          "systemicTherapies",
          "responses",
          "ngsReports",
          "msiFindings",
          "guidelineTherapies"
        ) ++
        Json.obj(
          "patient" -> patient,
          "diagnoses" -> Json.arr(diagnosis),
          "ngsReports" ->
            (if (hasReport)
               Vector(report ++ Json.obj("results" -> newResults))
             else
               Vector.empty[JsObject]),
          "msiFindings" -> msi,
          "guidelineTherapies" ->
            (if (drugs.nonEmpty && recommendation.isEmpty)
               Vector(therapy)
             else
               Vector.empty[JsObject]),
          "carePlans" -> carePlans,
          "systemicTherapies" -> systemic,
          "responses" -> responses
        )
    ).as[MTBPatientRecord]
  }
  def service(
    records: IndexedSeq[MTBPatientRecord],
    metric: MTBSimilarityMetric
  ): SimilarityService[SimilarityEngine.Now] = {
    val engine = new SimilarityEngine(new MTBAdapter,Seq(metric),metric.descriptor.id,Limits())
    val entries = records.map(engine.entry).sortBy(_.patientId)(Scoring.codePointOrdering)
    engine.bind(
      new CohortSource[EngineEntry[MTBEntry]] {
        def snapshot: Option[(Long,IndexedSeq[EngineEntry[MTBEntry]])] =
          Some(1L -> entries)
      }
    )
  }
  def request(
    id: String,
    preset: String = "GENE_PATHWAY",
    parameters: Map[String,JsValue] = Map.empty,
    states: Map[String,FeatureState.Value] = Map.empty
  ): SearchRequest =
    SearchRequest(
      Validation.Contract,
      UseCase.MTB,
      id,
      Some("dip-mtb-v0"),
      Some(preset),
      parameters,
      Some(states),
      Some("NONE"),
      Some(200)
    )
}

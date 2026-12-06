package de.dnpm.dip.similarity.mtb


import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.similarity.core.Coded
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import play.api.libs.json._

class ExtractionTests extends AnyFlatSpec
{
  import TestRecords._
  private val metric = new MTBSimilarityMetric(MTBResources.load())
  private def read(
    json: JsObject
  ) =
    json.as[MTBPatientRecord]
  private def extraction(
    json: JsObject
  ) =
    metric.represent(read(json))
  "MTB extraction" must "normalize HGVS and assign allele groups from protein and cDNA evidence" in {
    val resources = MTBResources.load()
    Seq(
      "p.Gly12Cys" -> "G12C",
      "ref:p.(Glu746_Ala750del)" -> "E746_A750del",
      "p.Gln1756ProfsTer74" -> "Q1756Pfs*74",
      "p.Arg213Ter" -> "R213*",
      "p.R213X" -> "R213X"
    ).foreach { case (in,out) =>
      Extraction.protein(in) mustBe out
    }
    Extraction.cdna("NM_000245.4:c.3028+1G>A") mustBe "c.3028+1G>A"
    (Extraction
      .group("BRCA1",MolecularKind.SNV,Some("Q1756Pfs*74"),None,resources,"Q1756Pfs*74")
      .contains("BRCA1_LOF")) mustBe true
    (Extraction.group("TP53",MolecularKind.SNV,Some("R213X"),None,resources,"R213X").isEmpty) mustBe true
    (Extraction
      .group("TP53",MolecularKind.SNV,None,Some("c.100-2A>G"),resources,"c.100-2A>G")
      .contains("TP53_LOF")) mustBe true
    (Extraction
      .group("MET",MolecularKind.SNV,Some("D1010A"),Some("c.3028+1G>A"),resources,"D1010A")
      .contains("MET_EX14")) mustBe true
    (Extraction
      .group("KRAS",MolecularKind.SNV,Some("G12C"),None,resources,"G12C")
      .contains("KRAS_G12C")) mustBe true
  }
  "MTB extraction" must "combine reports and apply variant, CNV and fusion eligibility rules" in {
    val base = build(
      "Q",
      "C34.1",
      62,
      "female",
      Seq(
        ("SNV","EGFR","T790M"),
        ("SNV","KRAS","G12C"),
        ("AMP","ERBB2,GRB7,OTHER",""),
        ("LOSS","TP53",""),
        ("AMP","MYC,PVT1,CASC8,CCAT1",""),
        ("GAIN","MET",""),
        ("FUSION","ALK","UNKNOWN"),
        ("FUSION","RET","NTRK1")
      )
    )
    val json = Json.toJsObject(base)
    val report = first(json,"ngsReports")
    val results = obj(report,"results")
    val snv = first(results,"simpleVariants")
    val vus =
      snv ++
        Json.obj(
          "gene" -> coding("VUSGENE"),
          "interpretation" -> coding("3",system = "https://www.ncbi.nlm.nih.gov/clinvar")
        )
    val empty = (snv - "proteinChange") ++ Json.obj("dnaChange" -> "NM:")
    val extra =
      report ++
        Json.obj("id" -> "second","results" -> (results ++ Json.obj("simpleVariants" -> Json.arr(vus,empty))))
    val representation = extraction(json ++ Json.obj("ngsReports" -> Json.arr(report,extra)))
    (representation.molecular.count(x => x.gene == "EGFR" && x.allele == "T790M") == 1) mustBe true
    representation.molecular.find(_.gene == "EGFR").get.kind mustBe MolecularKind.RESISTANCE
    (!representation.molecular.exists(x => Set("VUSGENE","MYC","PVT1","CASC8","CCAT1")(x.gene))) mustBe true
    representation.molecular.count(_.kind == MolecularKind.CNV_AMP) mustBe 3
    representation.molecular.filter(_.kind == MolecularKind.FUSION).map(_.gene).toSet mustBe Set("ALK","NTRK1")
    (representation.unscored.exists(x => x.gene == "VUSGENE" && x.kind == UnscoredKind.VUS)) mustBe true
    (representation.unscored.exists(x => x.gene == "MET" && x.kind == UnscoredKind.CNV_LOW_GAIN)) mustBe true
    // Duplicate codings with different HGNC codes still count as one symbol for the cap.
    val cnv =
      first(results,"copyNumberVariants") ++
        Json.obj(
          "reportedAffectedGenes" ->
            Json.arr(coding("1","ERBB2"),coding("2","ERBB2"),coding("3","GRB7"),coding("4","OTHER"))
        )
    val duplicate = report ++ Json.obj("results" -> (results ++ Json.obj("copyNumberVariants" -> Json.arr(cnv))))
    extraction(json ++ Json.obj("ngsReports" -> Json.arr(duplicate)))
      .molecular
      .count(_.kind == MolecularKind.CNV_AMP) mustBe 3
  }
  "MTB extraction" must "merge duplicate canonical variants and their allele groups deterministically" in {
    val base = Json.toJsObject(build("Q","C34.1",40,"female",Seq(("SNV","MET","E1000A"))))
    val report = first(base,"ngsReports")
    val results = obj(report,"results")
    val snv = first(results,"simpleVariants")
    val grouped = snv ++ Json.obj("dnaChange" -> "c.3028+1G>A")
    val ungrouped = snv ++ Json.obj("dnaChange" -> "c.100A>G")
    def extract(
      order: Seq[JsObject]
    ) =
      extraction(
        base ++
          Json.obj(
            "ngsReports" ->
              Json.arr(report ++ Json.obj("results" -> (results ++ Json.obj("simpleVariants" -> order))))
          )
      )
    val a = extract(Vector(grouped,ungrouped))
    (a.molecular.size == 1 && a.molecular.head.alleleGroup.contains("MET_EX14")) mustBe true
    a mustBe extract(Vector(ungrouped,grouped))
  }
  "MTB extraction" must "select the latest recorded biomarkers and apply MSI precedence" in {
    val report = first(template,"ngsReports")
    val results = obj(report,"results")
    def rep(
      id: String,
      date: String,
      value: Option[String]
    ): JsObject =
      report ++
        Json.obj(
          "id" -> id,
          "issuedOn" -> date,
          "results" ->
            ((results - "tmb") ++
              value.fold(Json.obj())(v =>
                Json.obj(
                  "tmb" ->
                    (obj(results,"tmb") ++
                      Json.obj("interpretation" -> coding(v,system = "dnpm-dip/mtb/ngs/tmb/interpretation")))
                )
              ))
        )
    val msi = first(template,"msiFindings")
    def ms(
      code: String
    ) =
      msi ++ Json.obj("interpretation" -> coding(code,system = "dnpm-dip/mtb/msi/interpretation"))
    val json =
      template ++
        Json.obj(
          "ngsReports" ->
            Json.arr(
              rep("a","2020-01-01",Some("low")),
              rep("a","2020-02-01",Some("high")),
              rep("z","2020-02-01",Some("intermediate")),
              rep("new","2021-01-01",None)
            ),
          "msiFindings" -> Json.arr(ms("stable"),ms("msi-low"),ms("mmr-deficient"))
        )
    extraction(json).biomarkers("tmb") mustBe "intermediate"
    extraction(json).biomarkers("msi") mustBe "unstable"
    (!extraction(json ++ Json.obj("msiFindings" -> Json.arr(ms("unknown")))).biomarkers.contains("msi")) mustBe
      true
    (!extraction(json - "msiFindings").biomarkers.contains("msi")) mustBe true
  }
  "MTB extraction" must "derive the main diagnosis, clinical values and eligible drugs" in {
    val diagnosis = first(template,"diagnoses")
    val history = obj(diagnosis,"type")
    val latest = first(history,"history")
    def diag(
      code: String,
      kind: String
    ) =
      diagnosis ++
        Json.obj(
          "recordedOn" -> "2020-07-31",
          "code" -> coding(code,system = "http://fhir.de/CodeSystem/bfarm/icd-10-gm"),
          "type" ->
            Json.obj(
              "history" ->
                Json.arr(latest ++ Json.obj("value" -> coding(kind,system = "dnpm-dip/mtb/diagnosis/type")))
            )
        )
    val patient = obj(template,"patient") ++ Json.obj("birthDate" -> "1960-06")
    val ecog = first(template,"performanceStatus")
    def ps(
      code: String
    ) =
      ecog ++ Json.obj("effectiveDate" -> "2020-01-01","value" -> coding(code,system = "ECOG"))
    val therapy = first(template,"guidelineTherapies")
    def ther(
      status: String,
      code: String,
      system: String
    ) =
      therapy ++
        Json.obj(
          "status" -> coding(status,system = "dnpm-dip/therapy/status"),
          "medication" -> Json.arr(coding(code,system = system))
        )
    val json =
      template ++
        Json.obj(
          "patient" -> patient,
          "diagnoses" -> Json.arr(diag("C18.1","secondary"),diag(" c34.1+*! ","main")),
          "performanceStatus" -> Json.arr(ps("1"),ps("3")),
          "guidelineTherapies" ->
            Json.arr(
              ther("not-done","L01FD01","http://fhir.de/CodeSystem/bfarm/atc"),
              ther("completed"," l01fd02 ","http://fhir.de/CodeSystem/bfarm/atc"),
              ther("completed","other","undefined")
            ),
          "systemicTherapies" -> Json.arr()
        )
    val representation = extraction(json)
    representation.entity.get.code mustBe "C34.1"
    (math.abs(representation.ageYears.get - (60.0 + 1.0 / 12.0)) < 1e-12) mustBe true
    (representation.ecog.contains(3)) mustBe true
    representation.drugs.map(_.code) mustBe Vector("L01FD02")
    new MTBAdapter().entry(read(json)).summary.mainDiagnosis.get.code mustBe "C34.1"
  }
  "MTB extraction" must "summarize the latest recommendation, best response and therapy status" in {
    val adapter = new MTBAdapter
    val base = adapter.entry(read(template))
    (base.summary.lastRecommendation.nonEmpty && base.facts.withRecommendation) mustBe true
    (base.facts.therapyStarted && base.facts.bestResponse.contains("CR")) mustBe true
    base.summary.bestResponse.get.response mustBe Coded("CR","komplette Remission")
    val response = first(template,"responses")
    val na = response ++ Json.obj("value" -> coding("NA",system = "RECIST"))
    val histories = (template \ "systemicTherapies")
      .as[Vector[JsObject]]
      .map { h =>
        val therapy =
          first(h,"history") ++
            Json.obj(
              "recordedOn" -> "2030-01-01",
              "status" -> coding("not-done",system = "dnpm-dip/therapy/status")
            )
        h ++ Json.obj("history" -> ((h \ "history").as[Vector[JsObject]] :+ therapy))
      }
    val noEvaluation = adapter.entry(
      read(template ++ Json.obj("responses" -> Json.arr(na),"systemicTherapies" -> histories))
    )
    (noEvaluation.summary.bestResponse.isEmpty && !noEvaluation.facts.therapyStarted) mustBe true
    val overview = adapter.overview(Vector(base,noEvaluation)).as[MTBOverview]
    (overview.hits == 2 && overview.withRecommendation.contains(2) && overview.therapyStarted.contains(1)) mustBe
      true
    (overview.evaluable.contains(1) && overview.responders.contains(1)) mustBe true
    overview.bestResponse.get.CR mustBe 1
    val empty = build("empty","C34.1",40,"unknown",hasReport = false)
    (adapter.entry(empty).summary.lastRecommendation.isEmpty) mustBe true
    (adapter.overview(Vector.empty).as[MTBOverview].evaluable.contains(0)) mustBe true
  }
}

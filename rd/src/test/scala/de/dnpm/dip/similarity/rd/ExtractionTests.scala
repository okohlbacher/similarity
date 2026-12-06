package de.dnpm.dip.similarity.rd


import java.net.URI
import TestData._
import de.dnpm.dip.rd.model.RDPatientRecord
import de.dnpm.dip.rd.gens.Generators._
import de.ekut.tbi.generators.Gen
import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._


class ExtractionTests
extends AnyFlatSpec
with Matchers
{
  private def rec(variants: Vector[JsObject],status: String = "confirmed"): RDPatientRecord =
    record(
    "EXTRACT",
    Vector("T:S1.M1.L1"),
    status,
    variants = variants
  )
  "Extraction" must "diagnosis extraction accepts exact supported URIs and drops OMIM and lookalikes" in {
    val original = rec(Vector.empty)
    val unsupported = Vector("https://www.omim.org","https://example.org/orpha","https://example.org/icd")
    unsupported.foreach { uri =>
      // The JSON reader rejects unsupported systems; in-memory DTOs can still contain them.
      val record = original.copy(diagnoses =
        original.diagnoses.map(d => d.copy(codes = d.codes.map(_.copy(system = URI.create(uri)))))
      )
      val repr = metric.represent(record)
      withClue(uri) {
        (repr.diagnoses.forall(_.codes.isEmpty)) mustBe true
      }
      withClue(uri) {
        (adapter.entry(record).summary.diagnoses.forall(_.isEmpty)) mustBe true
      }
      withClue(uri) {
        (Extraction.diagnosisCodes(repr.diagnoses).isEmpty) mustBe true
      }
    }
  }


  private def replaceVariants(
    record: RDPatientRecord,
    small: Vector[JsObject],
    cnv: Vector[JsObject],
    structural: Vector[JsObject]
  ): RDPatientRecord = {
    val recordJson = Json.toJsObject(record)
    val report = (recordJson \ "ngsReports").as[Vector[JsObject]].head ++
      Json.obj(
        "results" ->
          Json.obj("smallVariants" -> small,"copyNumberVariants" -> cnv,"structuralVariants" -> structural)
      )
    (recordJson ++ Json.obj("ngsReports" -> Json.arr(report))).as[RDPatientRecord]
  }
  "Extraction" must
    "inheritance modes, hemi and mitochondrial zygosity; incompatible recessive and unknown modes" in {
      val mappings = Vector(
        "dominant" -> InheritanceMode.AD,
        "recessive" -> InheritanceMode.AR,
        "X-linked" -> InheritanceMode.XLR,
        "mitochondrial" -> InheritanceMode.MT,
        "unclear" -> InheritanceMode.OTHER
      )
      mappings.foreach { case (code,mode) =>
        val record = metric.represent(rec(Vector(variant(" genea ","NM_123:c.1A>G",mode = Some(code)))))
        (record.genotype.head.gene) mustBe ("GENEA")
        (record.genotype.head.alleleKey) mustBe ("c.1A>G")
        (record.genotype.head.modes) mustBe (Set(mode))
      }
      def geneScore(zyg: String,modes: Vector[String]): ModalityScore = {
        val record = metric.represent(rec(modes.map(scoringMetric => variant("G","c.1A>G",zyg,mode = Some(scoringMetric)))))
        val c = Cohort(1L,Vector("candidate"),Vector(record))
        metric
          .score(c,metric.prepare(c),record,request("BALANCED","RD-Q1").copy(eligible = _ => true))
          .toOption
          .get
          .candidates
          .head
          .modalities(2)
      }
      (geneScore("hemi",Vector("X-linked")).s.contains(1.0)) mustBe true
      Vector("heterozygous","homoplasmic","heteroplasmic").foreach(z =>
        (geneScore(z,Vector("recessive")).s.contains(0.3)) mustBe true
      )
      (geneScore("comp-het",Vector("recessive")).s.contains(1.0)) mustBe true
      (geneScore("heterozygous",Vector("recessive","unclear")).s.contains(1.0)) mustBe true
    }
  "Extraction" must
    "feature inclusion, all reports, merging allele identities and record-display gene fallback" in {
      val variants = Vector(
        variant(" a ","NM:c.1A>G",acmg = "3"),
        variant("A"," c.1A>G ",zygosity = "homozygous",mode = Some("recessive")),
        variant("B","c.2T>C",acmg = "1",significance = "candidate"),
        variant("C","c.3T>C",acmg = "5",significance = "incidental"),
        variant("D","c.4T>C",acmg = "2")
      )
      val record = rec(variants)
      val g = metric.represent(record).genotype
      (g.map(_.gene)) mustBe (Vector("A","B"))
      (g.head.variants.size) mustBe (2)
      (g.head.modes) mustBe (Set(InheritanceMode.AD,InheritanceMode.AR))
      val noDisplay =
        variant("unused","c.1A>G") ++
          Json.obj("genes" -> Json.arr(coding(" hgnc:99 ","https://www.genenames.org"," ")))
      (metric.represent(rec(Vector(noDisplay))).genotype.head.gene) mustBe ("HGNC:99")
      val recordJson = Json.toJsObject(record)
      val reports = (recordJson \ "ngsReports").as[Vector[JsObject]]
      val twice = (recordJson ++ Json.obj("ngsReports" -> (reports ++ reports))).as[RDPatientRecord]
      (metric.represent(twice).genotype) mustBe (g)
      val extra = Json.toJsObject(rec(Vector(variant("SECOND","c.2T>C"))))
      val both = (recordJson ++ Json.obj("ngsReports" -> (reports ++ (extra \ "ngsReports").as[Vector[JsObject]]))).as[
        RDPatientRecord
      ]
      (metric.represent(both).genotype.map(_.gene)) mustBe (Vector("A","B","SECOND"))
    }
  "Extraction" must
    "CNV and structural variants with more than three distinct genes are excluded, small variants are retained" in {
      val genes = (1 to 4).map(n => coding(s"HGNC:$n","https://www.genenames.org",s"G$n"))
      val common = Json.obj(
        "genes" -> genes,
        "acmgClass" -> coding("4","https://www.acmg.net"),
        "significance" -> coding("primary","dnpm-dip/rd/variant/significance"),
        "cDNAChange" -> JsNull
      )
      val cnv = Json.toJsObject(genCopyNumberVariant(base.patient).next) ++ common
      val sv = Json.toJsObject(genStructuralVariant(base.patient).next) ++ common
      val small = variant("G","c.1A>G") ++ Json.obj("genes" -> genes)
      val record = rec(Vector.empty)
      (metric.represent(replaceVariants(record,Vector.empty,Vector(cnv),Vector(sv))).genotype.isEmpty) mustBe true
      (metric.represent(replaceVariants(record,Vector(small),Vector.empty,Vector.empty)).genotype.size) mustBe (4)
      val three = common ++ Json.obj("genes" -> genes.take(3))
      (metric
        .represent(replaceVariants(record,Vector.empty,Vector(cnv ++ three),Vector.empty))
        .genotype
        .map(_.alleleKey)) mustBe (Vector("-","-","-"))
    }
  "Extraction" must
    "unknown HPO terms are dropped with warning" in {
      val record = TestData.record("UNKNOWN",Vector("T:S1","T:S1.M1.L1","absent"))
      val query = metric.represent(record)
      (query.leaves.map(_.code)) mustBe (Vector("T:S1.M1.L1"))
      val metricRequest = request("BALANCED","RD-Q1")
      (metric.validate(metricRequest.parameters).isEmpty) mustBe true
      val description = metric.queryFeatures(query,metricRequest)
      (description.warnings.find(_.code == "UNKNOWN_TERMS").get.items) mustBe (List("absent"))
      (description.warnings.exists(_.code == "PROFILE_LOW_SPECIFICITY")) mustBe true
    }
  "Extraction" must
    "adapter pools, highest verification status, summary code order and overview count hits once" in {
      val all = Vector("confirmed","partial","provisional","unconfirmed").map(s =>
        adapter.entry(rec(Vector.empty,s))
      )
      (all.map(e => (e.solved,e.unsolved))) mustBe
        (Vector((true,false),(true,true),(true,true),(false,true)))
      val recordJson = Json.toJsObject(rec(Vector(variant("G","c.1A>G"))))
      val diagnosis = (recordJson \ "diagnoses").as[Vector[JsObject]].head
      val codes = Json.arr(
        coding("Z","https://www.bfarm.de/DE/Kodiersysteme/Terminologien/Alpha-ID-SE"),
        coding("A","http://fhir.de/CodeSystem/bfarm/icd-10-gm"),
        coding("ORPHA:1","https://www.orpha.net")
      )
      val mixed =
        (
          recordJson ++
            Json.obj(
              "diagnoses" ->
                Vector("unconfirmed","provisional","partial","confirmed").map(s =>
                  diagnosis ++
                    Json.obj(
                      "verificationStatus" -> coding(s,"dnpm-dip/rd/diagnosis/verification-status"),
                      "codes" -> codes
                    )
                )
            )
        ).as[RDPatientRecord]
      val e = adapter.entry(mixed)
      (e.summary.verificationStatus.get.code) mustBe ("confirmed")
      (e.summary.diagnoses.get.map(_.system)) mustBe
        (Vector(DiagnosisSystem.ORPHANET,DiagnosisSystem.ICD10GM,DiagnosisSystem.ALPHA_ID_SE))
      val overview = adapter.overview(Vector(e,e)).as[RDOverview]
      (overview.hits == 2 && overview.byVerificationStatus.get.confirmed == 2) mustBe true
      (overview.topDiagnoses.get.map(c => (c.code.code,c.count))) mustBe (Vector("ORPHA:1" -> 2))
      (overview.topGenes.get) mustBe (Vector(GeneCount("G",2)))
      (adapter.overview(Vector.empty).as[RDOverview].hits) mustBe (0)
    }
  "Extraction" must
    "unmodified DTO generator records extract without failures, including broad variant and status mixtures" in {
      val scoringMetric = new DipRDV0(RDResources.load())
      Vector
        .fill(200)(Gen.of[RDPatientRecord].next)
        .foreach { record =>
          val repr = scoringMetric.represent(record)
          (repr.genotype.map(g => (g.gene,g.alleleKey)).distinct.size) mustBe (repr.genotype.size)
          (repr.genotype.forall(_.variants.nonEmpty)) mustBe true
          (adapter.entry(record).patientId) mustBe (record.patient.id.value)
        }
    }
  "Extraction" must "HGVS normalization and onset age boundaries preserve the recorded sex display" in {
    (Extraction.cdna("NM_000245.4:c.3028+1G>A ").contains("c.3028+1G>A")) mustBe true
    (Extraction.cdna("NM: ").isEmpty) mustBe true
    (Extraction.protein("NP:p.(Gln1756ProfsTer74)").contains("Q1756Pfs*74")) mustBe true
    (Extraction.protein("p.Arg213X").contains("R213X")) mustBe true
    val record = rec(Vector(variant("G","NM:c.1A>G")))
    (metric.represent(record).genotype.head.variants.head.cDNAChange.contains("c.1A>G")) mustBe true
    (metric.represent(record).genotype.head.variants.head.proteinChange.contains("R1G")) mustBe true
    val recordJson = Json.toJsObject(record)
    val diagnosis = (recordJson \ "diagnoses").as[Vector[JsObject]].head
    Vector(
      "2000-12" -> "0-1",
      "2001-01" -> "1-5",
      "2006-01" -> "6-12",
      "2013-01" -> "13-17",
      "2018-01" -> "18-39",
      "2040-01" -> "40+"
    ).foreach { case (date,band) =>
      val rr = (recordJson ++ Json.obj("diagnoses" -> Json.arr(diagnosis ++ Json.obj("onsetDate" -> date)))).as[RDPatientRecord]
      (metric.represent(rr).ageBand.contains(band)) mustBe true
    }
    val unknown =
      (
        recordJson ++
          Json.obj(
            "diagnoses" -> Json.arr(diagnosis - "onsetDate"),
            "patient" ->
              ((recordJson \ "patient").as[JsObject] ++
                Json.obj("gender" -> coding("unknown","http://hl7.org/fhir/administrative-gender")))
          )
      ).as[RDPatientRecord]
    (metric.represent(unknown).ageBand.isEmpty && metric.represent(unknown).sex.isEmpty) mustBe true
    val display =
      (
        recordJson ++
          Json.obj(
            "patient" ->
              ((recordJson \ "patient").as[JsObject] ++
                Json.obj(
                  "gender" -> coding("female","http://hl7.org/fhir/administrative-gender","weiblich wie erfasst")
                ))
          )
      ).as[RDPatientRecord]
    (metric
      .queryFeatures(metric.represent(display),request("BALANCED","RD-Q1"))
      .features
      .find(_.id == "clin:sex")
      .get
      .display) mustBe ("weiblich wie erfasst")
  }

}

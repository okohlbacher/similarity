package de.dnpm.dip.similarity.rd


import org.scalatest.Assertion
import TestData._
import scala.jdk.CollectionConverters._
import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._


class RDMetricTests
extends AnyFlatSpec
with Matchers
{
  private def near(actual: Double,expected: Double): Assertion =
    withClue(s"$actual != $expected") {
      (math.abs(actual - expected) <= 1e-6) mustBe true
    }
  "RDMetric" must "LABEL_REASON follows both label columns and exposes one compact candidate note" in {
    val cohortValue = cohort()
    def scored(queryId: String,candidateId: String,preset: String): CandidateScore = {
      val query = cohortValue.members(cohortValue.ids.indexOf(queryId))
      metric
        .score(cohortValue,metric.prepare(cohortValue),query,request(preset,queryId))
        .toOption
        .get
        .candidates
        .find(_.patientId == candidateId)
        .get
    }
    val examples = Vector(
      (
        "RD-Q1",
        "RD-P1",
        "DIAGNOSE_ME",
        "Gemeinsames Gen SCN1A (gleiche Variante); Phänotyp-Evidenz mittel"
      ),
      ("RD-Q1","RD-P2","DIAGNOSE_ME","Gemeinsames Gen SCN1A (gleiches Gen); Phänotyp-Evidenz keine"),
      ("RD-Q1","RD-P3","DIAGNOSE_ME","Keine Regel erfüllt"),
      ("RD-Q1","RD-P4","MATCHMAKING","Gemeinsames Gen SCN1A (gleiches Gen); Phänotyp-Evidenz mittel"),
      (
        "RD-Q2",
        "RD-P5",
        "DIAGNOSE_ME",
        "Gemeinsames Gen GENEA (gleiche Variante; Erbgang nicht vereinbar); Phänotyp-Evidenz mittel"
      )
    )
    examples.foreach { case (queryId,candidateId,preset,text) =>
      val explanation = scored(queryId,candidateId,preset).explanation.get
      (explanation.matches.isEmpty && explanation.facts.isEmpty && explanation.extra.isEmpty) mustBe true
      (explanation.notes) mustBe (Vector(Note("LABEL_REASON",text,NoteTone.INFO,true,None)))
      (RowItems.of(explanation).notes) mustBe (Vector(RowNote(text,NoteTone.INFO)))
    }
    val query = cohortValue.members(cohortValue.ids.indexOf("RD-Q3")).copy(genotype = Vector.empty)
    val candidate = cohortValue.members(cohortValue.ids.indexOf("RD-P7")).copy(genotype = Vector.empty)
    val pair = Cohort(1L,Vector("Q","P"),Vector(query,candidate))
    val metricRequest = request("DIAGNOSE_ME","RD-Q3").copy(eligible = _ == "P")
    val noGene = metric.score(pair,metric.prepare(cohortValue),query,metricRequest).toOption.get.candidates.head
    (noGene.label) mustBe ("MEDIUM")
    (noGene.explanation.get.notes.head.text.startsWith("Phänotyp-Evidenz stark (Fixture term")) mustBe true
  }
  "RDMetric" must
    "low-specificity warning names the active count and ignored terms; diagnoses distinguish absent and unconfirmed" in {
      val cohortValue = cohort()
      val query = cohortValue.members(cohortValue.ids.indexOf("RD-Q1"))
      val metricRequest = request("DIAGNOSE_ME","RD-Q1")
      val one = metric.queryFeatures(query.copy(leaves = query.leaves.take(1)),metricRequest)
      (one.warnings.find(_.code == "PROFILE_LOW_SPECIFICITY").get.text) mustBe
        ("Nur 1 Phänotyp-Begriffe werden verglichen – die Ergebnisse sind wenig aussagekräftig.")
      val states = Map("ph:" + query.leaves.head.code -> FeatureState.IGNORE)
      val ignored = metric.queryFeatures(query,metricRequest.copy(featureStates = states))
      (ignored.warnings.find(_.code == "PROFILE_LOW_SPECIFICITY").get.text) mustBe
        (
          "Nur 2 Phänotyp-Begriffe werden verglichen – die Ergebnisse sind wenig aussagekräftig. Mindestens ein Begriff ist auf „nicht berücksichtigt“ gesetzt."
        )
      def diagnosisNote(query: RDRepr): String =
        metric
          .score(cohortValue,metric.prepare(cohortValue),query,metricRequest)
          .toOption
          .get
          .candidates
          .head
          .modalities
          .head
          .explanation
          .notes
          .head
          .text
      (diagnosisNote(query)) mustBe ("Die Diagnose des Indexpatienten ist nicht gesichert und wird nicht verglichen.")
      (diagnosisNote(query.copy(diagnoses = Vector.empty))) mustBe ("Keine Angaben beim Indexpatienten.")
      (ignored.labelLegend.get.startsWith("●●● hoch:")) mustBe true
    }
  "RDMetric" must "represent, prepare, score and engine reproduce the spec, including exact null counts" in {
    val cohortValue = cohort()
    val prepared = metric.prepare(cohortValue)
    (prepared.terms.size) mustBe (92)
    val similarityService = service()
    val examples = Vector(
      ("RD-Q1","RD-P1","DIAGNOSE_ME",1.0,1,1.0,1.0,1.0,"MEDIUM"),
      ("RD-Q1","RD-P2","DIAGNOSE_ME",0.518519,209,0.7,0.549177,1.0,"LOW"),
      ("RD-Q1","RD-P3","DIAGNOSE_ME",0.0,2000,-1.0,0.055556,0.666667,"NONE"),
      ("RD-Q1","RD-P4","MATCHMAKING",0.777778,6,0.7,0.703704,1.0,"HIGH"),
      ("RD-Q2","RD-P5","DIAGNOSE_ME",0.912707,1,0.3,0.662615,1.0,"MEDIUM"),
      ("RD-Q2","RD-P6","MATCHMAKING",0.901961,1,0.3,0.550654,1.0,"LOW"),
      ("RD-P6","RD-P5","SAME_DIAGNOSIS",0.823846,1,0.7,0.842154,1.0,"MEDIUM"),
      ("RD-Q3","RD-P7","DIAGNOSE_ME",1.0,0,1.0,0.944444,1.0,"HIGH")
    )
    examples
      .zipWithIndex
      .foreach { case ((queryId,candidateId,preset,phenotype,cnt,genotype,total,coverage,label),i) =>
        withClue(s"example ${i + 1}: ") {
          val query = cohortValue.members(cohortValue.ids.indexOf(queryId))
          val metricRequest = request(preset,queryId,states = metric.defaultFeatureStates(query,preset))
          val scored = metric
            .score(cohortValue,prepared,query,metricRequest)
            .toOption.get.candidates
            .find(_.patientId == candidateId)
            .get
          near(scored.modalities(1).s.get,phenotype)
          val detail = scored.modalities(1).explanation.extra.get.as[RDPhenotypeDetail]
          near(detail.negLog10p.get,-math.log10((cnt + 1).toDouble / 2001.0))
          (detail
            .nullBucket
            .contains(
              if (i == 1 || i == 2 || i == 3)
                NullBucket.Bucket0
              else
                NullBucket.Bucket1
            )) mustBe true
          (detail.dirPQ.isDefined) mustBe ((preset != "MATCHMAKING"))
          if (genotype < 0)
            (scored.modalities(2).s.isEmpty) mustBe true
          else
            near(scored.modalities(2).s.get,genotype)
          (scored.label) mustBe (label)
          val response = similarityService.search(search(queryId,preset),"test").toOption.get
          val row = response.results.find(_.patientId == candidateId).get
          near(row.S,total)
          near(row.C.get,coverage)
          (row.label) mustBe (label)
          (response.counts.eligible.contains(response.results.size)) mustBe true
          (response.counts.byLabel.get.values.sum) mustBe (response.results.size)
          (response
            .results
            .map(_.label)
            .map(l => metric.descriptor.labels.find(_.id == l).get.rank)
            .sliding(2)
            .forall(v => v.size < 2 || v.head >= v.last)) mustBe true
        }
      }
    val query = cohortValue.members(cohortValue.ids.indexOf("RD-Q1"))
    val states = query.leaves.map(t => "ph:" + t.code -> FeatureState.IGNORE).toMap
    val r9 = similarityService.search(search("RD-Q1","MATCHMAKING",states = Some(states)),"test").toOption.get
    val row =
      MetricLaws
        .explainedRows(similarityService,search("RD-Q1","MATCHMAKING",states = Some(states)),r9)
        .find(_.patientId == "RD-P4")
        .get
    (row.modalities(1).s.isEmpty) mustBe true
    val ignoredDetail = row.modalities(1).explanation.extra.get.as[RDPhenotypeDetail]
    (ignoredDetail.nullBucket.isEmpty && ignoredDetail.negLog10p.isEmpty && ignoredDetail.dirPQ.isEmpty) mustBe
      true
    (row.modalities(1).explanation.notes.head.code) mustBe ("ALL_IGNORED")
    near(row.S,0.444444)
    near(row.C.get,0.666667)
    (row.label) mustBe ("MEDIUM")
    (r9.overview.get.as[RDOverview].hits > 0) mustBe true
  }
  "RDMetric" must "resource loader, descriptor and provider registration" in {
    val loaded = RDResources.load()
    (loaded.hpo.version) mustBe ("2026-09-01")
    (loaded.versions.keys.toVector) mustBe (Vector("hpo"))
    (loaded.hpo.ancestors("HP:0000001")) mustBe (Set("HP:0000001"))
    (loaded.hpo.terms.size > 10000) mustBe true
    (java
      .util
      .ServiceLoader
      .load(classOf[SimilarityMetricProvider[_]])
      .iterator
      .asScala
      .exists(_.isInstanceOf[RDSimilarityMetricProviderImpl])) mustBe true
    (!sys.props.contains("dnpm.dip.similarity.rd.metrics")) mustBe true
    (!sys.props.contains("dnpm.dip.similarity.rd.metric.default")) mustBe true
    val engine = SimilarityEngine.load(new RDAdapter)
    (engine.metricIds) mustBe (Vector("dip-rd-v0"))
    (Json.toJson(metric.descriptor).as[MetricDescriptor]) mustBe (metric.descriptor)
    (metric.descriptor eq metric.descriptor) mustBe true
    val provider = new RDSimilarityMetricProviderImpl
    (provider.metrics eq provider.metrics) mustBe true
    (provider.metrics.head eq provider.metrics.head) mustBe true
  }
  "RDMetric" must "HPO validation rejects two roots" in {
    val table = HPOTable("test",Vector("A","B").map(id => id -> HPOTerm(id,Vector.empty,0,id)).toMap)
    (intercept[IllegalArgumentException](HPOTable.validate(table))
      .getMessage
      .contains("HPO table must have exactly one root")) mustBe true
  }
  "RDMetric" must "IC-zero profiles are unassessable and have no phenotype evidence" in {
    val patientRecords = Vector(record("ZERO-Q",Vector("T:ROOT")),record("ZERO-P",Vector("T:ROOT")))
    val cohortValue = cohort(patientRecords)
    val result =
      metric
        .score(cohortValue,metric.prepare(cohortValue),cohortValue.members.last,request("BALANCED","RD-Q1").copy(eligible = _ == "ZERO-P"))
        .toOption
        .get
    val phenotype = result.candidates.head.modalities(1)
    val detail = phenotype.explanation.extra.get.as[RDPhenotypeDetail]
    (phenotype.s.isEmpty && !phenotype.assessable) mustBe true
    (detail.level == PhenotypeLevel.NONE && detail.negLog10p.isEmpty) mustBe true
  }
  "RDMetric" must "default preset cases and first three SAME_DIAGNOSIS MUST codes" in {
    val query = metric.represent(records.find(adapter.patientId(_) == "RD-Q1").get)
    (metric.defaultPreset(query)) mustBe ("MATCHMAKING")
    (metric.defaultPreset(query.copy(genotype = Vector.empty))) mustBe ("DIAGNOSE_ME")
    Vector("confirmed","provisional","partial").foreach { status =>
      (metric.defaultPreset(
        query.copy(diagnoses = query.diagnoses.map(_.copy(verificationStatus = Coded(status,status))))
      )) mustBe ("DIAGNOSE_ME")
    }
    (metric.defaultPreset(query.copy(diagnoses = Vector.empty))) mustBe ("MATCHMAKING")
    val diagnosis = Vector("ORPHA:9","ORPHA:2","ORPHA:1","ORPHA:12").map(cohortValue =>
      DiagnosisCode(DiagnosisSystem.ORPHANET,cohortValue,cohortValue)
    )
    val states = metric.defaultFeatureStates(
      query.copy(diagnoses = Vector(RDDiagnosis(diagnosis,Coded("confirmed","gesichert")))),
      "SAME_DIAGNOSIS"
    )
    (states.keySet) mustBe (Set("dx:ORPHA:1","dx:ORPHA:12","dx:ORPHA:2"))
    (states.values.forall(_ == FeatureState.MUST)) mustBe true
  }
  "RDMetric" must "both pools false is Invalid" in {
    val similarityService = service()
    (similarityService
      .search(
        search("RD-Q1","BALANCED",Map("pools.solved" -> JsBoolean(false),"pools.unsolved" -> JsBoolean(false))),
        "test"
      )
      .left
      .toOption
      .get
      .isInstanceOf[SimilarityError.Invalid]) mustBe true
  }
}

package de.dnpm.dip.similarity.mtb


import scala.collection.immutable.AbstractSeq
import scala.util.Random
import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.mtb.gens.Generators._
import de.ekut.tbi.generators.Gen
import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import play.api.libs.json._

class GeneratedTests extends AnyFlatSpec
{
  import TestRecords._
  private val metric = new MTBSimilarityMetric(MTBResources.load())
  private lazy val records = {
    implicit val random: Random =
      new Random(2402L)
    Vector.fill(TestSettings.generatedRecordCount)(Gen.of[MTBPatientRecord].next)
  }
  "Generated MTB records" must "satisfy metric laws on generated records and requests" in {
    records.size mustBe TestSettings.generatedRecordCount
    (MetricLaws.check(new MTBAdapter,metric,records,2402L).isEmpty) mustBe true
  }
  "Generated MTB records" must "filter generated templates by expert and must-have conditions" in {
    val cohort =
      Vector.tabulate(200) { index =>
        build(
          f"P$index%03d",
          if (index % 5 == 0)
            "C34.1"
          else
            "C18.7",
          40 + index % 40,
          if (index % 2 == 0)
            "female"
          else
            "male",
          Seq(
            (
              "SNV",
              "KRAS",
              if (index % 3 == 0)
                "G12C"
              else
                "G12D"
            )
          ),
          Map(
            "tmb" ->
              (if (index % 4 == 0)
                 "high"
               else
                 "low")
          )
        )
      }
    val similarityService = service(cohort,metric)
    val requests = Vector(
      request("P000",parameters = Map("allModalitiesMustMatch" -> JsBoolean(true))),
      request("P000",states = Map("ent" -> FeatureState.MUST,"bio:tmb" -> FeatureState.MUST))
    )
    val accepted = Vector(
      Map("P060" -> "HIGH","P120" -> "HIGH","P180" -> "HIGH"),
      Map(
        "P020" -> "MEDIUM",
        "P040" -> "MEDIUM",
        "P060" -> "HIGH",
        "P080" -> "MEDIUM",
        "P100" -> "MEDIUM",
        "P120" -> "HIGH",
        "P140" -> "MEDIUM",
        "P160" -> "MEDIUM",
        "P180" -> "HIGH"
      )
    )
    requests
      .zip(accepted)
      .foreach { case (searchRequest,expected) =>
        val result = similarityService.search(searchRequest,"test").toOption.get
        (result.counts.eligible.contains(expected.size)) mustBe true
        result.results.map(row => row.patientId -> row.label).toMap mustBe expected
      }
  }
  "Generated MTB records" must "discard candidates without reading explanation-only findings" in {
    val query = metric.represent(build("Q","C34.1",62,"female",Seq(("SNV","KRAS","G12C"))))
    val unreadable =
      new AbstractSeq[UnscoredFeature] with IndexedSeq[UnscoredFeature] {
        def length: Int =
          1
        def apply(
          index: Int
        ): UnscoredFeature =
          throw new AssertionError("discarded explanation was built")
      }
    val candidate = query.copy(
      entity = Some(Coded("C18.7","Colon")),
      molecular = Vector.empty,
      unscored = unreadable
    )
    val cohort = Cohort(1L,Vector("Q","P"),Vector(query,candidate))
    Vector(
      Map("allModalitiesMustMatch" -> JsBoolean(true)) -> Map.empty[String,FeatureState.Value],
      Map.empty[String,JsValue] -> Map("ent" -> FeatureState.MUST)
    ).foreach { case (overrides,states) =>
      val values = Validation.complete(metric.descriptor,Nil,Some("GENE_PATHWAY"),overrides)
      (metric
        .score(cohort,(),query,MetricRequest(values,states,200,"NONE",_ == "P"))
        .toOption
        .get
        .candidates
        .isEmpty) mustBe true
    }
  }
  "Generated MTB records" must "produce equal repeated explanations with identical JSON" in {
    val query = metric.represent(build("Q","C34.1",62,"female",Seq(("SNV","KRAS","G12C"))))
    val cohort = Cohort(1L,Vector("P"),Vector(query))
    val values = Validation.complete(metric.descriptor,Nil,Some("GENE_PATHWAY"),Map.empty)
    def row =
      metric
        .explain(cohort,(),query,MetricRequest(values,Map.empty,200,"NONE",_ => true),Vector(0))
        .toOption
        .get
        .head
    val first = row
    val second = row
    first mustBe second
    implicit val modalityWrites: OWrites[ModalityScore] =
      Json.writes[ModalityScore]
    implicit val candidateWrites: OWrites[CandidateScore] =
      Json.writes[CandidateScore]
    Json.stringify(Json.toJson(first)) mustBe Json.stringify(Json.toJson(second))

  }
  "Generated MTB records" must "obey score bounds, self similarity, symmetry and resistance isolation" in {
    val values = Validation.complete(
      metric.descriptor,
      Nil,
      Some("GENE_PATHWAY"),
      Map("clinical.ecog" -> JsBoolean(true))
    )
    def score(
      query: MTBRepr,
      candidate: MTBRepr
    ): CandidateScore = {
      val cohort = Cohort(1L,Vector("Q","P"),Vector(query,candidate))
      metric
        .score(cohort,metric.prepare(cohort),query,MetricRequest(values,Map.empty,200,"NONE",_ == "P"))
        .toOption
        .get
        .candidates
        .head
    }
    records
      .zip(records.drop(1))
      .foreach { case (first,second) =>
        val query = metric.represent(first)
        val candidate = metric.represent(second)
        val row = score(query,candidate)
        val self = score(query,query)
        val reverse = score(candidate,query)
        self.modalities.flatMap(_.s).foreach(x => (math.abs(x - 1) < 1e-12) mustBe true)
        row.modalities.flatMap(_.s).foreach(x => (x >= 0 && x <= 1) mustBe true)
        row
          .modalities
          .zip(reverse.modalities)
          .filterNot { case (forward,_) =>
            forward.modality == "molecular"
          }
          .foreach { case (x,y) =>
            x.s mustBe y.s
          }
        val detail = row.modalities(1).explanation.extra.get.as[MTBMolecularDetail]
        (detail.O <= math.min(detail.selfQ,detail.selfP).toDouble) mustBe true
        val keys = detail
          .matches
          .map(x => (x.queryFeature.gene,x.queryFeature.kind.toString,x.queryFeature.allele))
        keys mustBe keys.sorted
        detail
          .matches
          .foreach(m =>
            (m.queryFeature.kind == MolecularKind.RESISTANCE) mustBe
              (m.candidateFeature.kind == MolecularKind.RESISTANCE)
          )
        val aggregate = WeightedSum.aggregate(metric.descriptor,values,row)
        (aggregate.S >= 0 && aggregate.S <= aggregate.C.get && aggregate.C.get <= 1) mustBe true
      }
  }
  "Generated MTB records" must "preserve representations and result JSON under report permutations" in {
    val sample = records.take(12)
    val shuffled = sample
      .reverse
      .map { record =>
        record.copy(ngsReports =
          record
            .ngsReports
            .map(
              _.reverse
                .map { report =>
                  report.copy(results =
                    report
                      .results
                      .copy(
                        simpleVariants = report.results.simpleVariants.map(_.reverse),
                        copyNumberVariants = report.results.copyNumberVariants.map(_.reverse),
                        dnaFusions = report.results.dnaFusions.map(_.reverse),
                        rnaFusions = report.results.rnaFusions.map(_.reverse)
                      )
                  )
                }
            )
        )
      }
    sample
      .zip(shuffled.reverse)
      .foreach { case (first,second) =>
        metric.represent(first) mustBe metric.represent(second)
      }
    val request = TestRecords.request(sample.head.patient.id.value)
    val first = service(sample,metric).search(request,"test").toOption.get
    val second = service(shuffled,metric).search(request,"test").toOption.get
    Json.stringify(Json.toJson(first)) mustBe Json.stringify(Json.toJson(second))
  }
  "Generated MTB records" must "normalize gene symbols from recorded displays or codes" in {
    val snv = first(obj(first(template,"ngsReports"),"results"),"simpleVariants")
    def record(
      gene: JsObject
    ): MTBPatientRecord = {
      val report = first(template,"ngsReports")
      val results =
        obj(report,"results") ++ Json.obj("simpleVariants" -> Json.arr(snv ++ Json.obj("gene" -> gene)))
      (template ++ Json.obj("ngsReports" -> Json.arr(report ++ Json.obj("results" -> results)))).as[
        MTBPatientRecord
      ]
    }
    Seq(Some(" kras ") -> "KRAS",None -> "HGNC:6407",Some("  ") -> "HGNC:6407").foreach {
      case (display,expected) =>
        val gene =
          Json.obj("code" -> " hgnc:6407 ","system" -> "https://www.genenames.org/") ++
            display.fold(Json.obj())(d => Json.obj("display" -> d))
        (metric.represent(record(gene)).molecular.exists(_.gene == expected)) mustBe true
    }
  }
}

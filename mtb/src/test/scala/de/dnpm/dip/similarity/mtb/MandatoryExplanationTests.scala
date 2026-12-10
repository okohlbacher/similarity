package de.dnpm.dip.similarity.mtb


import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import play.api.libs.json._

class MandatoryExplanationTests extends AnyFlatSpec
{
  private val resources = MTBResources.load()
  private val metric = new MTBSimilarityMetric(resources)
  private def request(
    states: Map[String,FeatureState.Value] = Map.empty,
    cap: Int = 4
  ) =
    MetricRequest(
      Validation.complete(
        metric.descriptor,
        Nil,
        Some("GENE_PATHWAY"),
        Map("clinical.ecog" -> JsBoolean(true),"molecular.maxRung" -> JsNumber(cap))
      ),
      states,
      200,
      "NONE",
      _ => true
    )
  private def score(
    query: MTBRepr,
    candidate: MTBRepr,
    metricRequest: MetricRequest
  ): CandidateScore =
    metric.score(Cohort(1L,Vector("P"),Vector(candidate)),(),query,metricRequest).toOption.get.candidates.head
  private def feature(
    gene: String,
    kind: MolecularKind.Value,
    allele: String
  ) =
    MolecularFeature("mol:" + gene + "|" + kind + "|" + allele,gene,kind,allele,None)

  "Mandatory MTB features" must "show mandatory pathway partners without changing fusion assignments" in {
    val base = metric.represent(TestRecords.build("Q","C79.3",49,"female"))
    val query = base.copy(molecular =
      Vector(
        feature("ABL1",MolecularKind.FUSION,"BRCA1::ABL1"),
        feature("FGFR2",MolecularKind.FUSION,"MTOR::FGFR2"),
        feature("FGFR3",MolecularKind.FUSION,"ABCA4::FGFR3"),
        feature("FGFR3",MolecularKind.FUSION,"FGFR3::AACS"),
        feature("FGFR3",MolecularKind.FUSION,"FGFR3::ACAD10"),
        feature("TP53",MolecularKind.SNV,"E125_A132delinsGLHRFIVL")
      )
    )
    val candidate = base.copy(
      entity = Some(Coded("C79.9","Candidate")),
      molecular = Vector(
        feature("FGFR2",MolecularKind.FUSION,"AKT1::FGFR2"),
        feature("FGFR3",MolecularKind.FUSION,"ACAD10::FGFR3"),
        feature("FGFR3",MolecularKind.FUSION,"BRAFP1::FGFR3")
      )
    )
    val original = score(query,candidate,request())
    val row = score(query,candidate,request(Map(query.molecular.head.id -> FeatureState.MUST)))
    row.label mustBe original.label
    row.modalities.map(_.s) mustBe original.modalities.map(_.s)
    val molecularExplanation = row.modalities(1).explanation
    val detail = molecularExplanation.extra.get.as[MTBMolecularDetail]
    detail mustBe original.modalities(1).explanation.extra.get.as[MTBMolecularDetail]
    (detail.O == 3.0 && detail.selfQ == 6 && detail.selfP == 3) mustBe true
    (row.modalities(1).s.contains(0.5)) mustBe true
    val item = molecularExplanation.matches.find(_.query.flatMap(_.id).contains(query.molecular.head.id)).get
    (item.candidate.flatMap(_.id).contains(candidate.molecular.head.id)) mustBe true
    (item
      .relation
      .exists(metricRequest => metricRequest.code == "SAME_PATHWAY" && metricRequest.level.contains(4))) mustBe
      true
    item.relation.get.text mustBe "gleicher Signalweg (nicht gewertet)"
    (item.score.isEmpty && item.inRow) mustBe true
    (RowItems
      .of(molecularExplanation)
      .matches
      .exists(_.relation.exists(_.startsWith("gleicher Signalweg (nicht gewertet)")))) mustBe true
    (original.modalities(1).explanation.matches.find(_.query == item.query).get.candidate.isEmpty) mustBe true
    score(
      query.copy(molecular = query.molecular.reverse),
      candidate.copy(molecular = candidate.molecular.reverse),
      request(Map(query.molecular.head.id -> FeatureState.MUST))
    ) mustBe row
  }

  private lazy val generated = GeneratedRecords(200,2402L).map(metric.represent)
  Vector("entity","molecular","biomarker","therapy","clinical").foreach { modality =>
    "Mandatory MTB features" must s"show partners for generated mandatory $modality features in accepted rows" in {
      val cohort = Cohort(1L,generated.indices.map(_.toString),generated)
      val checked = Vector.newBuilder[Unit]
      val features = Vector.newBuilder[Unit]
      val supplemental = Vector.newBuilder[Unit]
      generated
        .take(4)
        .zipWithIndex
        .foreach { case (query,index) =>
          def eligibleRequest(
            states: Map[String,FeatureState.Value] = Map.empty,
            cap: Int = 4
          ) =
            request(states,cap).copy(eligible = _ != index.toString)
          val baseline =
            metric
              .score(cohort,(),query,eligibleRequest())
              .toOption
              .get
              .candidates
              .map(c => c.patientId -> c)
              .toMap
          metric
            .queryFeatures(query,request())
            .features
            .filter(feature => feature.settable && feature.active && feature.modality.contains(modality))
            .foreach { feature =>
              features += (())
              (
                if (modality == "molecular")
                  1 to 4
                else
                  4 to 4
              ).foreach { cap =>
                val metricRequest = eligibleRequest(Map(feature.id -> FeatureState.MUST),cap)
                val rows = metric.score(cohort,(),query,metricRequest).toOption.get.candidates
                (rows.forall(_.patientId != index.toString)) mustBe true
                rows.foreach { row =>
                  checked += (())
                  val explanation = row.modalities.find(_.modality == modality).get.explanation
                  modality match {
                    case "molecular" =>
                      val item = explanation.matches.filter(_.query.flatMap(_.id).contains(feature.id))
                      (item.size == 1 && item.head.candidate.nonEmpty && item.head.relation.nonEmpty) mustBe true
                      val detail = explanation.extra.get.as[MTBMolecularDetail]
                      (explanation
                        .matches
                        .filter(_.score.nonEmpty)
                        .forall(matched => !matched.relation.get.text.endsWith(" (nicht gewertet)"))) mustBe true
                      if (detail.unmatchedQuery.exists(_.id == feature.id)) {
                        supplemental += (())
                        val queryFeature = query.molecular.find(_.id == feature.id).get
                        val candidate = generated(row.patientId.toInt)
                        val best =
                          candidate
                            .molecular
                            .sortBy(candidateFeature =>
                              (candidateFeature.gene,candidateFeature.kind.toString,candidateFeature.allele)
                            )(
                              Ordering.Tuple3(
                                Scoring.codePointOrdering,
                                Scoring.codePointOrdering,
                                Scoring.codePointOrdering
                              )
                            )
                            .flatMap(candidateFeature =>
                              MTBScoring
                                .rung(queryFeature,candidateFeature,resources)
                                .filter(_ <= cap)
                                .map(rung =>
                                  MolecularMatch(queryFeature,candidateFeature,rung,MTBRules.lambda(rung))
                                )
                            )
                            .sortBy(_.rung)
                            .head
                        (item.head.candidate.flatMap(_.id).contains(best.candidateFeature.id)) mustBe true
                        (item.head.relation.get.level.contains(best.rung)) mustBe true
                        (item.head.score.isEmpty && item.head.inRow) mustBe true
                        (item.head.relation.get.text.endsWith(" (nicht gewertet)")) mustBe true
                        (RowItems
                          .of(explanation)
                          .matches
                          .exists(_.display.contains(item.head.candidate.getOrElse(item.head.query.get).display))) mustBe true
                      }
                    case "entity" =>
                      (explanation
                        .matches
                        .exists(matched =>
                          matched.query.nonEmpty && matched.candidate.nonEmpty &&
                            matched.relation.exists(_.tone != RelationTone.NONE)
                        )) mustBe true
                    case "therapy" =>
                      val code = feature.id.drop(5).take(5)
                      (explanation
                        .matches
                        .exists(matched =>
                          matched.query.flatMap(_.code).contains(code) && matched.candidate.nonEmpty &&
                            matched.relation.nonEmpty
                        )) mustBe true
                    case _ =>
                      val minimum =
                        feature.id match {
                          case "clin:age" =>
                            0.6
                          case "clin:ecog" =>
                            0.5
                          case _ =>
                            1.0
                        }
                      withClue(feature.id) {
                        (explanation
                          .facts
                          .exists(x =>
                            x.key == feature.id.drop(feature.id.indexOf(':') + 1) && x.query.nonEmpty &&
                              x.candidate.nonEmpty && x.used &&
                              (if (minimum == 1.0)
                                 x.score.contains(1.0)
                               else
                                 x.score.exists(_ >= minimum))
                          )) mustBe true
                      }
                  }
                  if (cap == 4) {
                    val old = baseline(row.patientId)
                    (row.label == old.label && row.modalities.map(_.s) == old.modalities.map(_.s)) mustBe true
                    row.modalities.map(_.explanation.extra) mustBe old.modalities.map(_.explanation.extra)
                  }
                }
              }
            }
        }
      (features.result().nonEmpty && checked.result().nonEmpty) mustBe true
      if (modality == "molecular")
        (supplemental.result().nonEmpty) mustBe true
      info(
        s"$modality: ${features.result().size} mandatory features, ${checked
            .result()
            .size} accepted rows, ${supplemental.result().size} supplemental partners"
      )
    }
  }

  "Mandatory MTB features" must "use descriptor granularity wording for entity relations" in {
    val query = metric.represent(TestRecords.build("Q","C34.1",49,"female"))
    val options = metric.descriptor.parameters.find(_.id == "entity.granularity").get.options.get
    Vector("C34.1","C34.9","C30.0")
      .zipWithIndex
      .foreach { case (code,index) =>
        val explanation =
          score(query,query.copy(entity = Some(Coded(code,code))),request()).modalities.head.explanation
        val term = Vector("gleicher ICD-10-Code","gleicher Dreisteller","gleicher ICD-10-Block")(index)
        explanation.matches.head.relation.get.text mustBe term
        (options(index).label.contains(term.replace("gleicher","gleichem"))) mustBe true
      }
  }
}

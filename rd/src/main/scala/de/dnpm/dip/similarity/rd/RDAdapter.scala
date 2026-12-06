package de.dnpm.dip.similarity.rd


import de.dnpm.dip.rd.model.RDPatientRecord
import de.dnpm.dip.rd.model.{
  RDDiagnosis => ModelDiagnosis
}
import de.dnpm.dip.similarity.core._
import play.api.libs.json._


final class RDAdapter
extends UseCaseAdapter[RDPatientRecord,RDEntry]
{
  val useCase = "RD"


  def patientId(record: RDPatientRecord): String =
    record.patient.id.value


  def entry(record: RDPatientRecord): RDEntry = {
    val diagnoses = Extraction.diagnoses(record)
    val codes = diagnoses
      .flatMap(_.codes)
      .groupBy(c => (c.system.id,c.code))
      .toIndexedSeq
      .sortBy(_._1)(Ordering.Tuple2(Ordering.Int,Extraction.ordering))
      .map(_._2.minBy(_.display)(Extraction.ordering))
    val status = Extraction.mainStatus(diagnoses)
    val genes = Extraction.genotype(record).map(_.gene).distinct.sorted(Extraction.ordering)
    val summary = RDSummary(
      None,
      Extraction.ageBand(record).map(AgeBand.withName),
      Extraction.coded(record.patient.gender),
      Extraction.coded(record.patient.vitalStatus),
      record.patient.managingSite.flatMap(_.display),
      None,
      Some(codes),
      status,
      None,
      None,
      Some(genes)
    )
    RDEntry(
      patientId(record),
      summary,
      Extraction.solved(diagnoses),
      diagnoses.exists(d =>
        Set(
          ModelDiagnosis.VerificationStatus.Unconfirmed,
          ModelDiagnosis.VerificationStatus.Partial,
          ModelDiagnosis.VerificationStatus.Provisional
        ).map(_.toString)(d.verificationStatus.code)
      ),
      RDOverviewFacts(status.map(_.code),Extraction.diagnosisCodes(diagnoses),genes)
    )
  }


  def summary(entry: RDEntry): JsObject =
    Json.toJsObject(entry.summary)


  def overview(hits: IndexedSeq[RDEntry]): JsObject = {
    val statuses = hits.flatMap(_.facts.verificationStatus)
    val diagnoses = hits
      .flatMap(_.facts.diagnoses.groupBy(_.code).values.map(_.minBy(_.display)(Extraction.ordering)))
      .groupBy(_.code)
      .toIndexedSeq
      .sortBy { case (code,codes) =>
        (-codes.size,code)
      }(Ordering.Tuple2(Ordering.Int,Extraction.ordering))
      .take(RDScoringConstants.OverviewLimit)
      .map { case (_,codes) =>
        CodeCount(codes.minBy(_.display)(Extraction.ordering),codes.size)
      }
    val genes = hits
      .flatMap(_.facts.genes.distinct)
      .groupBy(identity)
      .toIndexedSeq
      .sortBy { case (gene,geneOccurrences) =>
        (-geneOccurrences.size,gene)
      }(Ordering.Tuple2(Ordering.Int,Extraction.ordering))
      .take(RDScoringConstants.OverviewLimit)
      .map { case (gene,geneOccurrences) =>
        GeneCount(gene,geneOccurrences.size)
      }
    Json.toJsObject(
      RDOverview(
        hits.size,
        None,
        None,
        None,
        None,
        None,
        Some(
          StatusCounts(
            statuses.count(_ == ModelDiagnosis.VerificationStatus.Confirmed.toString),
            statuses.count(_ == ModelDiagnosis.VerificationStatus.Partial.toString),
            statuses.count(_ == ModelDiagnosis.VerificationStatus.Provisional.toString),
            statuses.count(_ == ModelDiagnosis.VerificationStatus.Unconfirmed.toString)
          )
        ),
        Some(diagnoses),
        Some(genes)
      )
    )
  }


  val filters: Seq[ParameterSpec] = Vector(
    "pools.solved" -> RDDisplay.FalleMitVerdachtsDiagnose,
    "pools.unsolved" -> RDDisplay.FalleMitOffenerDiagnose
  ).map { case (id,label) =>
    ParameterSpec(
      id = id,
      kind = "BOOLEAN",
      modality = None,
      label = label,
      description = Some(
        if (id == "pools.solved")
          RDDisplay.MindestensEineBestatigteTeilweiseBestatigteOderVorlaufige
        else
          RDDisplay.MindestensEineNichtBestatigteTeilweiseBestatigteOder
      ),
      unit = None,
      options = None,
      ordered = false,
      min = None,
      max = None,
      step = None,
      default = JsBoolean(true),
      visibility = Visibility.USER,
      enabledWhen = None
    )
  }


  val constraints: Seq[Constraint] = Seq(
    Constraint(
      ConstraintKind.AT_LEAST_ONE_TRUE,
      Vector("pools.solved","pools.unsolved"),
      RDDisplay.WahlenSieMindestensEineFallgruppe
    )
  )


  def admits(candidate: RDEntry,query: RDEntry,values: Map[String,JsValue]): Boolean =
    (values.get("pools.solved").forall(_.as[Boolean]) && candidate.solved) ||
      (values.get("pools.unsolved").forall(_.as[Boolean]) && candidate.unsolved)
}

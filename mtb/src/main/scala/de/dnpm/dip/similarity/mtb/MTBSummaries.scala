package de.dnpm.dip.similarity.mtb


import de.dnpm.dip.model.Therapy
import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.similarity.core.{Coded,Scoring}
import play.api.libs.json._

/** Adapter facts do not depend on any metric representation. */
private[mtb] object MTBSummaries
{
  import RecordFields._
  private implicit val stringOrdering: Ordering[String] = Scoring.codePointOrdering

  private[mtb] def responseDisplay(response: Coded): Coded =
    response.copy(display = MTBTexts.recistDisplays.getOrElse(response.code,response.display))

  def entry(
    record: MTBPatientRecord
  ): MTBEntry = {
    val recommendation = record
      .getCarePlans
      .flatMap(_.medicationRecommendations.toList.flatten)
      // latest care plan date; on the same date the highest priority (1) wins
      .sortBy(value => (value.issuedOn.toEpochDay,-value.priority.code.value.toIntOption.getOrElse(Int.MaxValue),value.id.value))
      .lastOption
      .map { value =>
        LastRecommendation(
          value.issuedOn.toString,
          value
            .medication
            .toVector
            .map(coding => {
              val value = coded(coding)
              if (coding.system == atcSystem)
                value.copy(code = upper(value.code))
              else
                value
            })
            .groupBy(_.code)
            .toVector
            .sortBy { case (code,_) =>
              code
            }
            .map { case (_,codings) =>
              codings.minBy(_.display)
            },
          value.levelOfEvidence.map(_.grading.code.value)
        )
      }
    val responseOrder = Vector("CR","PR","MR","SD","PD")
    val best = record
      .getResponses
      .filter(value => responseOrder.contains(value.value.code.value))
      .sortBy(value =>
        (responseOrder.indexOf(value.value.code.value),-value.effectiveDate.toEpochDay,value.id.value)
      )
      .headOption
      .map(value => BestResponse(responseDisplay(coded(value.value)),value.effectiveDate.toString))
    val summary = MTBSummary(
      Some(math.floor(age(record)).toInt),
      None,
      coded(record.patient.gender),
      coded(record.patient.vitalStatus),
      record.patient.managingSite.map(coded(_).display),
      Some(entityCode(record)),
      None,
      None,
      recommendation,
      best,
      None
    )
    MTBEntry(
      record.patient.id.value,
      summary,
      MTBOverviewFacts(
        recommendation.nonEmpty,
        record
          .getSystemicTherapies
          .exists(h => h.latest.basedOn.nonEmpty && h.latest.status.code.value != Therapy.Status.NotDone.toString),
        best.map(_.response.code)
      )
    )
  }
  def overview(
    hits: IndexedSeq[MTBEntry]
  ): JsObject = {
    def count(
      code: String
    ) =
      hits.count(_.facts.bestResponse.contains(code))
    Json.toJsObject(
      MTBOverview(
        hits.size,
        Some(hits.count(_.facts.withRecommendation)),
        Some(hits.count(_.facts.therapyStarted)),
        Some(hits.count(_.facts.bestResponse.nonEmpty)),
        Some(count("CR") + count("PR")),
        Some(ResponseCounts(count("CR"),count("PR"),count("MR"),count("SD"),count("PD"))),
        None,
        None,
        None
      )
    )
  }
}

package de.dnpm.dip.similarity.mtb


import java.util.Locale
import java.time.YearMonth
import java.time.temporal.ChronoUnit
import de.dnpm.dip.coding.Coding
import de.dnpm.dip.coding.atc.ATC
import de.dnpm.dip.mtb.model._
import de.dnpm.dip.similarity.core.Coded

/** Record semantics shared by summary extraction and metrics. */
private[mtb] object RecordFields
{
  val atcSystem = Coding.System[ATC].uri
  def upper(
    value: String
  ): String =
    value.trim.toUpperCase(Locale.ROOT)
  def coded[S](
    coding: Coding[S]
  ): Coded =
    Coded(
      coding.code.value.trim,
      coding.display.map(_.trim).filter(_.nonEmpty).getOrElse(coding.code.value.trim)
    )
  // Scoring specification 1.3: trim/uppercase ICD-10 and strip trailing marker characters +*!.
  def entityCode(
    record: MTBPatientRecord
  ): Coded =
    coded(main(record).code).copy(code = upper(main(record).code.code.value).replaceAll("[+*!]+$",""))
  def main(
    record: MTBPatientRecord
  ): MTBDiagnosis =
    record
    .diagnoses
    .toList
    .find(diagnosis => diagnosis.`type`.latestBy(_.date).value.code.value == MTBDiagnosis.Type.Main.toString)
    .getOrElse(record.diagnoses.head)
  // Scoring specification 1.3: months between birth and diagnosis / 12; recordedOn proxies the diagnosis date.
  def age(
    record: MTBPatientRecord
  ): Double =
    ChronoUnit.MONTHS.between(record.patient.birthDate,YearMonth.from(main(record).recordedOn)).toDouble /
      MTBRules.monthsPerYear
}

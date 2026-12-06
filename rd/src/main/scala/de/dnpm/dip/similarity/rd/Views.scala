package de.dnpm.dip.similarity.rd


import de.dnpm.dip.similarity.core._
import play.api.libs.json._


final case class DiagnosisCode
(
  system: DiagnosisSystem.Value,
  code: String,
  display: String
)


object DiagnosisCode
{
  implicit val format: OFormat[DiagnosisCode] = RDJsonSupport.withNulls.format[DiagnosisCode]
}


final case class StatusCounts
(
  confirmed: Int,
  partial: Int,
  provisional: Int,
  unconfirmed: Int
)


object StatusCounts
{
  implicit val format: OFormat[StatusCounts] = RDJsonSupport.withNulls.format[StatusCounts]
}


final case class CodeCount
(
  code: Coded,
  count: Int
)


object CodeCount
{
  implicit val format: OFormat[CodeCount] = RDJsonSupport.withNulls.format[CodeCount]
}


final case class GeneCount
(
  gene: String,
  count: Int
)


object GeneCount
{
  implicit val format: OFormat[GeneCount] = RDJsonSupport.withNulls.format[GeneCount]
}


final case class RDSummary
(
  ageYears: Option[Int],
  ageBand: Option[AgeBand.Value],
  sex: Coded,
  vitalStatus: Coded,
  managingSite: Option[String],
  mainDiagnosis: Option[Coded],
  diagnoses: Option[IndexedSeq[DiagnosisCode]],
  verificationStatus: Option[Coded],
  lastRecommendation: Option[LastRecommendation],
  bestResponse: Option[BestResponse],
  genes: Option[IndexedSeq[String]]
)


object RDSummary
{
  implicit val format: OFormat[RDSummary] = RDJsonSupport.withNulls.format[RDSummary]
}


final case class RDOverview
(
  hits: Int,
  withRecommendation: Option[Int],
  therapyStarted: Option[Int],
  evaluable: Option[Int],
  responders: Option[Int],
  bestResponse: Option[ResponseCounts],
  byVerificationStatus: Option[StatusCounts],
  topDiagnoses: Option[IndexedSeq[CodeCount]],
  topGenes: Option[IndexedSeq[GeneCount]]
)


object RDOverview
{
  implicit val format: OFormat[RDOverview] = RDJsonSupport.withNulls.format[RDOverview]
}


final case class LastRecommendation
(
  issuedOn: String,
  medications: IndexedSeq[Coded],
  levelOfEvidence: Option[String]
)


object LastRecommendation
{
  implicit val format: OFormat[LastRecommendation] = RDJsonSupport.withNulls.format[LastRecommendation]
}


final case class BestResponse
(
  response: Coded,
  date: String
)


object BestResponse
{
  implicit val format: OFormat[BestResponse] = RDJsonSupport.withNulls.format[BestResponse]
}


final case class ResponseCounts
(
  CR: Int,
  PR: Int,
  MR: Int,
  SD: Int,
  PD: Int
)


object ResponseCounts
{
  implicit val format: OFormat[ResponseCounts] = RDJsonSupport.withNulls.format[ResponseCounts]
}

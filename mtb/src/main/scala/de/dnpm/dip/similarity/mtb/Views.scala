package de.dnpm.dip.similarity.mtb


import de.dnpm.dip.similarity.core._
import play.api.libs.json._

/** Latest medication recommendation across care plans (amendment A8). */
final case class LastRecommendation
(
  issuedOn: String,
  medications: IndexedSeq[Coded],
  levelOfEvidence: Option[String]
)
object LastRecommendation
{
  implicit val format: OFormat[LastRecommendation] =
    MTBJsonSupport.withNulls.format[LastRecommendation]
}
/** Best recorded RECIST response and its date (amendment A2). */
final case class BestResponse
(
  response: Coded,
  date: String
)
object BestResponse
{
  implicit val format: OFormat[BestResponse] =
    MTBJsonSupport.withNulls.format[BestResponse]
}
/** Counts of best RECIST responses among hits (amendment A3). */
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
  implicit val format: OFormat[ResponseCounts] =
    MTBJsonSupport.withNulls.format[ResponseCounts]
}
/** Record-derived row summary; fields for the other use case remain explicit nulls in the transport. */
final case class MTBSummary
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
object MTBSummary
{
  implicit val format: OFormat[MTBSummary] =
    MTBJsonSupport.withNulls.format[MTBSummary]
}
/** Aggregate clinical facts over all eligible hits, including rows beyond the result limit (amendment A3). */
final case class MTBOverview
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
object MTBOverview
{
  implicit val format: OFormat[MTBOverview] =
    MTBJsonSupport.withNulls.format[MTBOverview]
}

/** Diagnosis coding shape retained for the shared summary transport; unused by MTB summaries. */
final case class DiagnosisCode
(
  system: DiagnosisSystem.Value,
  code: String,
  display: String
)
object DiagnosisCode
{
  implicit val format: OFormat[DiagnosisCode] =
    MTBJsonSupport.withNulls.format[DiagnosisCode]
}

/** Verification counts retained for the shared overview transport; unused by MTB overviews. */
final case class StatusCounts
(
  confirmed: Int,
  partial: Int,
  provisional: Int,
  unconfirmed: Int
)
object StatusCounts
{
  implicit val format: OFormat[StatusCounts] =
    MTBJsonSupport.withNulls.format[StatusCounts]
}

/** Code frequency shape retained for the shared overview transport; unused by MTB overviews. */
final case class CodeCount
(
  code: Coded,
  count: Int
)
object CodeCount
{
  implicit val format: OFormat[CodeCount] =
    MTBJsonSupport.withNulls.format[CodeCount]
}

/** Gene frequency shape retained for the shared overview transport; unused by MTB overviews. */
final case class GeneCount
(
  gene: String,
  count: Int
)
object GeneCount
{
  implicit val format: OFormat[GeneCount] =
    MTBJsonSupport.withNulls.format[GeneCount]
}

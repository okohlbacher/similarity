package de.dnpm.dip.similarity.mtb


import de.dnpm.dip.similarity.core._
import play.api.libs.json._

/** Molecular feature metadata in query-feature extra (transport contract 4.1). */
final case class MTBMolecularFeatureExtra
(
  kind: MolecularKind.Value,
  allele: String,
  alleleGroup: Option[String]
)
object MTBMolecularFeatureExtra
{
  implicit val format: OFormat[MTBMolecularFeatureExtra] =
    MTBJsonSupport
    .withNulls
    .format[MTBMolecularFeatureExtra]
}
/** Entity codes, rung and concordance in Explanation.extra (transport contract 4.6). */
final case class MTBEntityDetail
(
  queryCode: Option[Coded],
  candidateCode: Option[Coded],
  rung: Option[Int],
  accepted: Boolean,
  concordant: Boolean
)
object MTBEntityDetail
{
  implicit val format: OFormat[MTBEntityDetail] =
    MTBJsonSupport.taggedFormat(
      "mtb-entity",
      MTBJsonSupport.withNulls.format[MTBEntityDetail]
    )
}
/** Matching, overlap, label rung and unmatched findings in Explanation.extra (transport contract 4.6). */
final case class MTBMolecularDetail
(
  matching: Matching.Value,
  O: Double,
  selfQ: Int,
  selfP: Int,
  bestRung: Option[Int],
  matches: IndexedSeq[MolecularMatch],
  unmatchedQuery: IndexedSeq[MolecularFeature],
  candidateOnly: IndexedSeq[MolecularFeature],
  unscored: IndexedSeq[UnscoredFeature]
)
object MTBMolecularDetail
{
  implicit val format: OFormat[MTBMolecularDetail] =
    MTBJsonSupport.taggedFormat(
      "mtb-molecular",
      MTBJsonSupport.withNulls.format[MTBMolecularDetail]
    )
}
/** One selected query/candidate edge with its molecular rung and ladder weight. */
final case class MolecularMatch
(
  queryFeature: MolecularFeature,
  candidateFeature: MolecularFeature,
  rung: Int,
  lambda: Double
)
object MolecularMatch
{
  implicit val format: OFormat[MolecularMatch] =
    MTBJsonSupport.withNulls.format[MolecularMatch]
}
/** Scored normalized alteration with id mol:<gene>|<kind>|<allele> and optional allele group. */
final case class MolecularFeature
(
  id: String,
  gene: String,
  kind: MolecularKind.Value,
  allele: String,
  alleleGroup: Option[String]
)
object MolecularFeature
{
  implicit val format: OFormat[MolecularFeature] =
    MTBJsonSupport.withNulls.format[MolecularFeature]
}
/** VUS or low-level gain retained for explanation without contributing to scores. */
final case class UnscoredFeature
(
  gene: String,
  kind: UnscoredKind.Value,
  allele: Option[String]
)
object UnscoredFeature
{
  implicit val format: OFormat[UnscoredFeature] =
    MTBJsonSupport.withNulls.format[UnscoredFeature]
}
/** Compared classes and shared defining biomarkers in Explanation.extra (transport contract 4.6). */
final case class MTBBiomarkerDetail
(
  parts: IndexedSeq[BiomarkerPart],
  definingShared: IndexedSeq[BiomarkerKey.Value]
)
object MTBBiomarkerDetail
{
  implicit val format: OFormat[MTBBiomarkerDetail] =
    MTBJsonSupport.taggedFormat(
      "mtb-biomarker",
      MTBJsonSupport.withNulls.format[MTBBiomarkerDetail]
    )
}
/** One biomarker comparison, including missing values and whether it contributes. */
final case class BiomarkerPart
(
  key: BiomarkerKey.Value,
  query: Option[Coded],
  candidate: Option[Coded],
  score: Option[Double],
  used: Boolean
)
object BiomarkerPart
{
  implicit val format: OFormat[BiomarkerPart] =
    MTBJsonSupport.withNulls.format[BiomarkerPart]
}
/** Drug overlap at the selected granularity in Explanation.extra (transport contract 4.6). */
final case class MTBTherapyDetail
(
  granularity: TherapyGranularity.Value,
  shared: IndexedSeq[TherapyItem],
  queryOnly: IndexedSeq[TherapyItem],
  candidateOnly: IndexedSeq[TherapyItem]
)
object MTBTherapyDetail
{
  implicit val format: OFormat[MTBTherapyDetail] =
    MTBJsonSupport.taggedFormat(
      "mtb-therapy",
      MTBJsonSupport.withNulls.format[MTBTherapyDetail]
    )
}
/** Therapy key at the selected granularity with original ATC codings from each side. */
final case class TherapyItem
(
  code: String,
  queryDrugs: IndexedSeq[Coded],
  candidateDrugs: IndexedSeq[Coded]
)
object TherapyItem
{
  implicit val format: OFormat[TherapyItem] =
    MTBJsonSupport.withNulls.format[TherapyItem]
}
/** Compared clinical attributes in Explanation.extra (transport contract 4.6). */
final case class MTBClinicalDetail
(
  parts: IndexedSeq[ClinicalPart]
)
object MTBClinicalDetail
{
  implicit val format: OFormat[MTBClinicalDetail] =
    MTBJsonSupport.taggedFormat(
      "mtb-clinical",
      MTBJsonSupport.withNulls.format[MTBClinicalDetail]
    )
}
/** One clinical comparison with recorded displays, optional score and usage flag. */
final case class ClinicalPart
(
  key: ClinicalKey.Value,
  query: Option[Coded],
  candidate: Option[Coded],
  score: Option[Double],
  used: Boolean
)
object ClinicalPart
{
  implicit val format: OFormat[ClinicalPart] =
    MTBJsonSupport.withNulls.format[ClinicalPart]
}

private[mtb] object MTBJsonSupport
{
  val withNulls = Json.configured(JsonConfiguration(optionHandlers = OptionHandlers.WritesNull))

  def taggedFormat[A](
    tag: String,
    base: OFormat[A]
  ): OFormat[A] =
    OFormat(
      Reads(json =>
        (json \ "type")
          .validate[String]
          .flatMap {
            case `tag` =>
              base.reads(json)
            case _ =>
              JsError("Unknown detail type")
          }
      ),
      OWrites[A](value => Json.obj("type" -> tag) ++ base.writes(value))
    )
}

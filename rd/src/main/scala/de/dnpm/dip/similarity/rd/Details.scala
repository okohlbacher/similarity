package de.dnpm.dip.similarity.rd


import de.dnpm.dip.similarity.core._
import play.api.libs.json._


final case class RDPhenotypeDetail
(
  mode: PhenotypeMode.Value,
  s: Option[Double],
  dirQP: Option[Double],
  dirPQ: Option[Double],
  negLog10p: Option[Double],
  level: PhenotypeLevel.Value,
  nullBucket: Option[NullBucket.Value],
  perQueryTerm: IndexedSeq[PerQueryTerm],
  candidateOnlyTerms: IndexedSeq[Coded],
  exclusionConflicts: IndexedSeq[Coded]
)


object RDPhenotypeDetail
{
  implicit val format: OFormat[RDPhenotypeDetail] = RDJsonSupport.taggedFormat(
    "rd-phenotype",
    RDJsonSupport.withNulls.format[RDPhenotypeDetail]
  )
}


final case class PerQueryTerm
(
  queryTerm: Coded,
  bestCandidateTerm: Option[Coded],
  commonAncestor: Option[Coded],
  ic: Option[Double]
)


object PerQueryTerm
{
  implicit val format: OFormat[PerQueryTerm] = RDJsonSupport.withNulls.format[PerQueryTerm]
}


final case class RDGenotypeDetail
(
  gene: Option[String],
  rung: Option[Int],
  compatible: Option[Boolean],
  biallelicRequired: Option[Boolean],
  queryVariants: IndexedSeq[GenotypeVariant],
  candidateVariants: IndexedSeq[GenotypeVariant],
  otherSharedGenes: IndexedSeq[String],
  queryOnlyGenes: IndexedSeq[String],
  candidateOnlyGenes: IndexedSeq[String]
)


object RDGenotypeDetail
{
  implicit val format: OFormat[RDGenotypeDetail] = RDJsonSupport.taggedFormat(
    "rd-genotype",
    RDJsonSupport.withNulls.format[RDGenotypeDetail]
  )
}


final case class GenotypeVariant
(
  id: String,
  gene: String,
  alleleKey: String,
  cDNAChange: Option[String],
  proteinChange: Option[String],
  zygosity: Option[Coded],
  acmgClass: Option[Coded],
  modeOfInheritance: Option[Coded],
  mode: Option[InheritanceMode.Value]
)


object GenotypeVariant
{
  implicit val format: OFormat[GenotypeVariant] = RDJsonSupport.withNulls.format[GenotypeVariant]
}


final case class RDDiagnosisDetail
(
  queryCodes: IndexedSeq[Coded],
  candidateCodes: IndexedSeq[Coded],
  sharedCodes: IndexedSeq[Coded],
  candidateVerificationStatus: Option[Coded]
)


object RDDiagnosisDetail
{
  implicit val format: OFormat[RDDiagnosisDetail] = RDJsonSupport.taggedFormat(
    "rd-diagnosis",
    RDJsonSupport.withNulls.format[RDDiagnosisDetail]
  )
}


final case class RDClinicalDetail
(
  parts: IndexedSeq[ClinicalPart]
)


object RDClinicalDetail
{
  implicit val format: OFormat[RDClinicalDetail] = RDJsonSupport.taggedFormat(
    "rd-clinical",
    RDJsonSupport.withNulls.format[RDClinicalDetail]
  )
}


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
  implicit val format: OFormat[ClinicalPart] = RDJsonSupport.withNulls.format[ClinicalPart]
}


private[rd] object RDJsonSupport
{
  val withNulls = Json.configured(JsonConfiguration(optionHandlers = OptionHandlers.WritesNull))


  def taggedFormat[A](tag: String,base: OFormat[A]): OFormat[A] =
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

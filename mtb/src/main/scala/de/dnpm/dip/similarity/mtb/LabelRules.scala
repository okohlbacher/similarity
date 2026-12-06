package de.dnpm.dip.similarity.mtb


/** Scoring specification 5.1. IGNORE removes entity evidence from LOW, but waives the HIGH prerequisite. */
object LabelRules
{
  import MTBRules._
  /** Scoring specification 5.1, amendment A1: clinical-only LOW needs at least two parts and score ≥0.9. */
  def label(
    bestRung: Option[Int],
    concordant: Boolean,
    tumourAgnostic: Boolean,
    entityIgnored: Boolean,
    definingShared: Boolean,
    therapy: Option[Double],
    clinical: Option[Double],
    clinicalParts: Int
  ): String = {
    val entityConcordant = concordant && !entityIgnored
    if (bestRung.exists(_ <= alleleGroupRung) && (entityConcordant || tumourAgnostic || entityIgnored))
      "HIGH"
    else if (bestRung.exists(_ <= geneRung) || definingShared)
      "MEDIUM"
    else if (
      bestRung.contains(pathwayRung) || entityConcordant || therapy.exists(_ > differentScore) ||
      (clinicalParts >= minimumClinicalParts && clinical.exists(_ >= clinicalThreshold))
    )
      "LOW"
    else
      "NONE"
  }
}

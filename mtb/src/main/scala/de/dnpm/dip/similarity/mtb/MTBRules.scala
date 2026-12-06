package de.dnpm.dip.similarity.mtb


private[mtb] object MTBRules
{
  // Scoring specification 2.4: θ_all requires a score of at least 0.3.
  val allModalitiesThreshold = 0.3
  // Scoring specification 2.4: expert filtering starts at weight step mittel (2).
  val minimumWeightStep = 2

  // Scoring specification 3.1: identical normalized ICD-10 codes are rung 1.
  val sameCodeRung = 1
  // Scoring specification 3.1: a shared ICD-10 category is rung 2.
  val sameCategoryRung = 2
  // Scoring specification 3.1: a shared neoplasm block is rung 3.
  val sameBlockRung = 3
  // Scoring specification 3.1: a category uses the first three characters.
  val categoryLength = 3
  // Scoring specification 3.1: scores indexed by rung; no match scores zero.
  val entityScores = Vector(0.0,1.0,0.7,0.4)
  // Scoring specification 3.1: entity granularity limits admissible rungs.
  val entityCaps = Map("CODE" -> sameCodeRung,"CATEGORY" -> sameCategoryRung,"BLOCK" -> sameBlockRung)

  // Scoring specification 3.2.3: same variant or fusion driver is rung 1.
  val variantRung = 1
  // Scoring specification 3.2.3: a shared allele group is rung 2.
  val alleleGroupRung = 2
  // Scoring specification 3.2.3: same gene and kind is rung 3.
  val geneRung = 3
  // Scoring specification 3.2.3: a shared pathway is rung 4.
  val pathwayRung = 4
  // Scoring specification 3.2.3: ladder weights λ by rung, with rarity factor ω = 1.
  val lambda = Vector(0.0,1.0,0.6,0.35,0.15)

  // Scoring specification 3.2.5: Tversky penalty for unmatched query features.
  val alpha = 1.0
  // Scoring specification 3.2.5: Tversky penalty for unmatched candidate features.
  val beta = 0.5

  // Scoring specification 3.3 and 3.5: equal biomarker or sex values score one.
  val equalScore = 1.0
  // Scoring specification 3.3 and 3.5: different biomarker or sex values score zero.
  val differentScore = 0.0

  // Scoring specification 3.4: ATC level four.
  val atc4Length = 5

  // Scoring specification 3.5: age similarity decreases over 25 years.
  val ageScale = 25.0
  // Scoring specification 3.5: ECOG similarity decreases over two grades.
  val ecogScale = 2.0
  // Scoring specification 3.6: age must-have permits at most ten years difference.
  val mustAgeYears = 10
  // Scoring specification 3.6: ECOG must-have permits at most one grade difference.
  val mustEcog = 1

  // Scoring specification 5.1, amendment A1: clinical-only LOW needs two compared parts.
  val minimumClinicalParts = 2
  // Scoring specification 5.1, amendment A1: clinical-only LOW needs similarity at least 0.9.
  val clinicalThreshold = 0.9

  // Scoring specification 1.3: diagnosis age is the month difference divided by twelve.
  val monthsPerYear = 12.0
  // Scoring specification 3.2.1: CNVs with more than three distinct genes are not scored.
  val maximumCnvGenes = 3
  // Scoring specification 1.3: zero is the lowest accepted ECOG code.
  val minimumEcog = 0
  // Scoring specification 1.3: five is the highest accepted ECOG code.
  val maximumEcog = 5
  // Scoring specification 3.2.1: ClinVar 4/5 is a stop-gap until oncogenicity annotation exists.
  val scoredVariantClasses = Set("4","5")
  // Scoring specification 3.2.1: class 3 variants remain unscored VUS.
  val uncertainVariantClass = "3"
}

package de.dnpm.dip.similarity.rd


private[rd] object RDScoringConstants
{
  // Scoring specification 4.2.4: draw 2,000 null profiles per size bucket.
  val NullSamples = 2000


  // Scoring specification 4.2.4: reset the Park–Miller seed for each null computation.
  val NullSeed = 4242L


  // Scoring specification 4.2.4: Park–Miller multiplicative recurrence.
  val RandomMultiplier = 16807L


  // Scoring specification 4.2.4: Park–Miller prime modulus.
  val RandomModulus = 2147483647L


  // Scoring specification 4.2.4: tolerance when counting null scores at least as large.
  val EvidenceTolerance = 1e-12


  // Scoring specification 4.2.4: HIGH threshold on −log10(p).
  val HighEvidence = 3.3


  // Scoring specification 4.2.4: MEDIUM threshold on −log10(p).
  val MediumEvidence = 2.0


  // Scoring specification 4.2.4: LOW threshold on −log10(p).
  val LowEvidence = 1.5

  // Scoring specification 4.3.2: a shared known allele is rung 1.
  val SameVariantRung = 1


  // Scoring specification 4.3.2: a shared gene without a shared known allele is rung 2.
  val SameGeneRung = 2


  // Scoring specification 4.3.2: compatible rung 1 scores one.
  val SameVariantScore = 1.0


  // Scoring specification 4.3.2: compatible rung 2 scores 0.7.
  val SameGeneScore = 0.7


  // Scoring specification 4.3.2: an inheritance-incompatible shared gene scores 0.3.
  val IncompatibleGeneScore = 0.3


  // Scoring specification 4.3.2: two different allele keys establish biallelic status.
  val BiallelicAlleleCount = 2

  // Scoring specification 4.3.1: broad structural variants are excluded.
  val MaxStructuralVariantGenes = 3

  // Scoring specification 1.5: onset before twelve months belongs to band 0–1.
  val InfantMonths = 12


  // Scoring specification 1.5: onset before six years belongs to band 1–5.
  val PreschoolMonths = 72


  // Scoring specification 1.5: onset before thirteen years belongs to band 6–12.
  val ChildhoodMonths = 156


  // Scoring specification 1.5: onset before eighteen years belongs to band 13–17.
  val AdolescentMonths = 216


  // Scoring specification 1.5: onset before forty years belongs to band 18–39.
  val AdultMonths = 480

  // Scoring specification 4.5: adjacent onset bands receive partial credit.
  val AdjacentAgeScore = 0.5

  // Scoring specification 4.4 and 4.5: exact diagnosis/clinical matches score one.
  val FullMatchScore = 1.0


  // Scoring specification 4.4 and 4.5: different diagnosis/clinical values score zero.
  val NoMatchScore = 0.0

  // Scoring specification 7.1: fewer than three active leaves trigger the low-specificity warning.
  val MinimumInformativeProfileSize = 3

  // Scoring specification 2.2: SAME_DIAGNOSIS marks at most the first three diagnosis features MUST.
  val MaxDefaultDiagnosisFeatures = 3

  // Scoring specification 2.4: expert filter applies at weight step mittel.
  val ExpertWeightStep = 2


  // Scoring specification 2.4: θ_all requires an assessable score of at least 0.3.
  val ExpertThreshold = 0.3

  // Scoring specification amendments A3: overview list limit.
  val OverviewLimit = 5
}

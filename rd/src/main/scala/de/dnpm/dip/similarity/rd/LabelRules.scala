package de.dnpm.dip.similarity.rd


/** Content-defined RD labels independent of modality weights. */
object LabelRules
{

  /** Scoring specification 5.2: gene-first rules for matchmaking or no active query leaves, regardless of score. */
  def label(
    level: PhenotypeLevel.Value,
    gene: Boolean,
    compatible: Boolean,
    matchmaking: Boolean,
    queryLeafSetEmpty: Boolean
  ): String = {
    if (matchmaking || queryLeafSetEmpty) {
      if (gene && compatible && level <= PhenotypeLevel.MEDIUM)
        "HIGH"
      else if (gene && compatible)
        "MEDIUM"
      else if (gene)
        "LOW"
      else
        "NONE"
    } else {
      if (level == PhenotypeLevel.HIGH && gene && compatible)
        "HIGH"
      else if ((level <= PhenotypeLevel.MEDIUM && gene) || level == PhenotypeLevel.HIGH)
        "MEDIUM"
      else if (level <= PhenotypeLevel.LOW || gene)
        "LOW"
      else
        "NONE"
    }
  }
}

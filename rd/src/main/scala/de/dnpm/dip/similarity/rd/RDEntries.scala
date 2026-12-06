package de.dnpm.dip.similarity.rd


import de.dnpm.dip.similarity.core.Coded


final case class RDEntry
(
  patientId: String,
  summary: RDSummary,
  solved: Boolean,
  unsolved: Boolean,
  facts: RDOverviewFacts
)


final case class RDOverviewFacts
(
  verificationStatus: Option[String],
  diagnoses: IndexedSeq[Coded],
  genes: IndexedSeq[String]
)

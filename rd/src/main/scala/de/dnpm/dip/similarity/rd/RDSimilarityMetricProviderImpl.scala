package de.dnpm.dip.similarity.rd


import de.dnpm.dip.rd.model.RDPatientRecord
import de.dnpm.dip.similarity.core._


final class RDSimilarityMetricProviderImpl
extends SimilarityMetricProvider[RDPatientRecord]
{
  val useCase = "RD"


  lazy val metrics: Seq[SimilarityMetric[RDPatientRecord]] = Seq(new DipRDV0(RDResources.load()))
}

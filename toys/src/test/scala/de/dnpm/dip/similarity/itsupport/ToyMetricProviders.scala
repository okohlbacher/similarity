package de.dnpm.dip.similarity.itsupport


import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.rd.model.RDPatientRecord
import de.dnpm.dip.similarity.core._


class ToyMTBMetricProviderImpl
extends SimilarityMetricProvider[MTBPatientRecord]
{
  val useCase: String = "MTB"


  val metrics: Seq[SimilarityMetric[MTBPatientRecord]] =
    Seq(new ToyGeneJaccard(GeneSets.mtb),new ToyOpaqueTopK(GeneSets.mtb))

}


class ToyRDMetricProviderImpl
extends SimilarityMetricProvider[RDPatientRecord]
{
  val useCase: String = "RD"


  val metrics: Seq[SimilarityMetric[RDPatientRecord]] =
    Seq(new ToyGeneJaccard(GeneSets.rd),new ToyOpaqueTopK(GeneSets.rd))

}

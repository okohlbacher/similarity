package de.dnpm.dip.similarity.rd


import scala.collection.mutable
import de.dnpm.dip.similarity.core.Coded


/** Recorded diagnosis codes and their verification status, retained independently of scoring eligibility. */
final case class RDDiagnosis
(
  codes: IndexedSeq[DiagnosisCode],
  verificationStatus: Coded
)

/** Merged allele feature retaining every recorded variant and all inheritance modes. */
final case class RDGenotypeFeature
(
  gene: String,
  alleleKey: String,
  variants: IndexedSeq[GenotypeVariant],
  modes: Set[InheritanceMode.Value]
)

/** Observed terms reduced to leaves before ignoring features, all diagnoses and genotype merged by gene/allele. */
final case class RDRepr
(
  leaves: IndexedSeq[Coded],
  diagnoses: IndexedSeq[RDDiagnosis],
  genotype: IndexedSeq[RDGenotypeFeature],
  ageBand: Option[String],
  sex: Option[String],
  unknownTerms: IndexedSeq[String],
  sexDisplay: Option[String] = None
)

/** Sorted term multiset over the entire cohort, including the index patient. */
final case class RDCohortTerms
(
  terms: IndexedSeq[String]
)
{
  private val nulls = mutable
    .LinkedHashMap
    .empty[(IndexedSeq[String],Boolean),Vector[Vector[Double]]]


  private[rd] val maxNullDistributions = 32


  private[rd] def nullDistributionEntries: Int =
    synchronized(nulls.size)

  // LRU eviction bounds retained buckets; independent misses compute outside the lock.
  private[rd] def nullDistribution(
    leaves: IndexedSeq[String],
    symmetric: Boolean
  )(
    compute: => Vector[Vector[Double]]
  ): Vector[Vector[Double]] = {
    val key = (leaves,symmetric)
    def cached(): Option[Vector[Vector[Double]]] = {
      val value = nulls.remove(key)
      value.foreach { distribution =>
        nulls.put(key,distribution)
        ()
      }
      value
    }
    synchronized(cached()).getOrElse {
      val result = compute
      synchronized {
        cached().getOrElse {
          if (nulls.size >= maxNullDistributions) {
            nulls.remove(nulls.head._1)
            ()
          }
          nulls.put(key,result)
          result
        }
      }
    }
  }
}

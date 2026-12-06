package de.dnpm.dip.similarity.core


/** Publishes immutable cohort snapshots atomically to concurrent readers. */
trait CohortSource[X]
{
  /** Returns version and code-point-sorted members atomically, or None until ready; changed content increases version, equal versions mean equal content. */
  def snapshot: Option[(Long,IndexedSeq[X])]
}

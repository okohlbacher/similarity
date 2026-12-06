package de.dnpm.dip.similarity.rd


import scala.collection.immutable.SeqMap


/** Bundled HPO table and response provenance for the default RD metric. */
final case class RDResources
(
  hpo: HPOTable,
  versions: SeqMap[String,String]
)


object RDResources
{

  /** Loads the bundled HPO table and reports its release. */
  def load(): RDResources = {
    val hpo = HPOTable.load()
    RDResources(hpo,SeqMap("hpo" -> hpo.version))
  }
}

package de.dnpm.dip.similarity.itsupport


import de.dnpm.dip.coding.Coding
import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.rd.model.RDPatientRecord
import java.util.Locale


object GeneSets
{

  def symbol[S](
    coding: Coding[S]
  ): String =
    coding.display.filter(_.trim.nonEmpty).getOrElse(coding.code.value).trim.toUpperCase(Locale.ROOT)


  def mtb(
    record: MTBPatientRecord
  ): Set[String] = {
    val genes = record.getNgsReports.flatMap { report =>
      val r = report.results
      r.simpleVariants.toList.flatten.map(v => symbol(v.gene)) ++
        r.copyNumberVariants.toList.flatten.flatMap(_.reportedAffectedGenes.toList.flatten.map(symbol(_))) ++
        r.dnaFusions.toList.flatten.flatMap(v =>
          List(symbol(v.fusionPartner5prime.gene),symbol(v.fusionPartner3prime.gene))
        ) ++
        r.rnaFusions.toList.flatten.flatMap(v =>
          List(symbol(v.fusionPartner5prime.gene),symbol(v.fusionPartner3prime.gene))
        )
    }
    genes.toSet
  }


  def rd(
    record: RDPatientRecord
  ): Set[String] =
    record.getNgsReports.flatMap(_.variants).flatMap(_.genes.toList.flatten.map(symbol(_))).toSet

}

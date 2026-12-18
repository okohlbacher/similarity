package de.dnpm.dip.similarity.mtb


import scala.util.matching.Regex
import de.dnpm.dip.model.{
  Gender,
  Therapy
}
import de.dnpm.dip.coding.Coding
import de.dnpm.dip.mtb.model._
import de.dnpm.dip.similarity.core._

private[mtb] object Extraction
{
  import RecordFields._
  import MTBRules._
  private implicit val stringOrdering: Ordering[String] = Scoring.codePointOrdering
  // Amendment A10: record display is the symbol; absent display leaves the HGNC code unresolved.
  def symbol[S](
    coding: Coding[S]
  ): String =
    upper(coding.display.filter(_.trim.nonEmpty).getOrElse(coding.code.value))
  private val amino =
    "Ala:A Arg:R Asn:N Asp:D Cys:C Gln:Q Glu:E Gly:G His:H Ile:I Leu:L Lys:K Met:M Phe:F Pro:P Ser:S Thr:T Trp:W Tyr:Y Val:V Sec:U Pyl:O Xaa:X Ter:*"
      .split(" ")
      .map(_.split(":"))
  def cdna(
    input: String
  ): String =
    input.substring(input.lastIndexOf(':') + 1).trim
  // Scoring specification 1.4: strip reference/prefix/parentheses, translate amino acids; X is not *.
  def protein(
    input: String
  ): String =
    amino
      .foldLeft(cdna(input).stripPrefix("p.").replace("(","").replace(")",""))(
        (value,
          pair
        ) => value.replace(pair(0),pair(1))
      )
      .trim
  private final case class NormalizedAllele
  (
    protein: Option[String],
    cdna: Option[String],
    value: Option[String]
  )
  private def allele(
    variant: SNV
  ): NormalizedAllele = {
    val proteinChange = variant.proteinChange.map(value => protein(value.value)).filter(_.nonEmpty)
    val cdnaChange = Some(cdna(variant.dnaChange.value)).filter(_.nonEmpty)
    NormalizedAllele(proteinChange,cdnaChange,proteinChange.orElse(cdnaChange))
  }
  private def therapies(
    record: MTBPatientRecord
  ) =
    record.getGuidelineTherapies ++ record.getSystemicTherapies.map(_.latest)
  def group(
    gene: String,
    kind: MolecularKind.Value,
    proteinChange: Option[String],
    cdnaChange: Option[String],
    resources: MTBResources,
    allele: String
  ): Option[String] = {
    def found(
      pattern: Option[Regex],
      input: Option[String]
    ) =
      pattern.exists(re => input.exists(variant => re.findFirstIn(variant).nonEmpty))
    val lofRule = resources.roleTable.lofRule
    resources
      .roleTable
      .genes
      .get(gene)
      .toList
      .flatMap(_.alleleGroups)
      .find { entry =>
        entry.kinds.contains(kind.toString) && kind != MolecularKind.RESISTANCE &&
        (if (entry.lof)
           lofRule.cnvTypes.contains(allele) || found(Some(lofRule.proteinPattern),proteinChange) ||
           found(Some(lofRule.cdnaPattern),cdnaChange)
         else
           found(entry.proteinPattern,proteinChange) || found(entry.cdnaPattern,cdnaChange) ||
           (entry.proteinRegex.isEmpty && entry.cdnaRegex.isEmpty))
      }
      .map(_.id)
  }
  def feature(
    gene: String,
    kind: MolecularKind.Value,
    allele: String,
    resources: MTBResources,
    proteinChange: Option[String] = None,
    cdnaChange: Option[String] = None
  ): MolecularFeature =
    MolecularFeature(
      s"mol:$gene|$kind|$allele",
      gene,
      kind,
      allele,
      group(gene,kind,proteinChange,cdnaChange,resources,allele)
    )

  def represent(
    record: MTBPatientRecord,
    resources: MTBResources
  ): MTBRepr = {
    val reports = record.getNgsReports
    val snvs = reports.flatMap(_.results.simpleVariants.toList.flatten)
    val cnvs = reports.flatMap(_.results.copyNumberVariants.toList.flatten)
    // Scoring specification 3.2.1: ClinVar classes 4/5 stand in for unavailable oncogenicity annotation.
    val simple = snvs.flatMap { variant =>
      val normalized = allele(variant)
      val gene = symbol(variant.gene)
      normalized
        .value
        .filter(_ => variant.interpretation.exists(value => scoredVariantClasses(value.code.value)))
        .map { allele =>
          val resistance = normalized
            .protein
            .exists(value => resources.roleTable.genes.get(gene).exists(_.resistance.contains(value)))
          feature(
            gene,
            if (resistance)
              MolecularKind.RESISTANCE
            else
              MolecularKind.SNV,
            allele,
            resources,
            normalized.protein,
            normalized.cdna
          )
        }
    }
    // PM4Onco driver evidence: scored SNVs with a COSMIC identifier.
    val cosmic = snvs.collect {
      case variant if variant.externalIds.exists(_.exists(_.system == COSMIC.codingSystem.uri)) =>
        allele(variant).value.toList.flatMap(value =>
          // Either kind: the resistance table decides later which one the feature takes.
          List(MolecularKind.SNV,MolecularKind.RESISTANCE).map(kind => s"mol:${symbol(variant.gene)}|$kind|$value")
        )
    }.flatten.toSet
    val copyNumber = cnvs.flatMap { variant =>
      val genes = variant.reportedAffectedGenes.toList.flatten.map(symbol(_)).toSet.toVector.sorted
      val kind =
        variant.`type`.code.value match {
          case code if code == CNV.Type.HighLevelGain.toString =>
            Some(MolecularKind.CNV_AMP)
          case code if code == CNV.Type.Loss.toString =>
            Some(MolecularKind.CNV_LOSS)
          case _ =>
            None
        }
      // Scoring specification 3.2.1: the CNV limit counts distinct normalized genes.
      if (genes.size > maximumCnvGenes)
        Nil
      else
        kind.toList.flatMap(kind => genes.map(entry => feature(entry,kind,variant.`type`.code.value,resources)))
    }
    def fusion(
      firstGene: String,
      secondGene: String
    ): Option[MolecularFeature] = {
      val drivers = resources.roleTable.fusionDrivers
      val driver =
        if (drivers.contains(secondGene))
          Some(secondGene)
        else
          Option.when(drivers.contains(firstGene))(firstGene)
      driver.map(entry => feature(entry,MolecularKind.FUSION,s"$firstGene::$secondGene",resources))
    }
    val fusions = reports.flatMap { report =>
      report
        .results
        .dnaFusions
        .toList
        .flatten
        .flatMap(variant =>
          fusion(symbol(variant.fusionPartner5prime.gene),symbol(variant.fusionPartner3prime.gene))
        ) ++
        report
          .results
          .rnaFusions
          .toList
          .flatten
          .flatMap(variant =>
            fusion(symbol(variant.fusionPartner5prime.gene),symbol(variant.fusionPartner3prime.gene))
          )
    }
    val unscored =
      snvs
        .filter(_.interpretation.exists(_.code.value == uncertainVariantClass))
        .map(variant => UnscoredFeature(symbol(variant.gene),UnscoredKind.VUS,allele(variant).value)) ++
        cnvs
          .filter(_.`type`.code.value == CNV.Type.LowLevelGain.toString)
          .flatMap(
            _.reportedAffectedGenes
              .toList
              .flatten
              .map(entry =>
                UnscoredFeature(symbol(entry),UnscoredKind.CNV_LOW_GAIN,Some(CNV.Type.LowLevelGain.toString))
              )
          )
    val ordered = reports.sortBy(value => (value.issuedOn.toEpochDay,value.id.value)).reverse
    val tmb = ordered.iterator.flatMap(_.results.tmb.flatMap(_.interpretation)).take(1).toList.headOption
    val hrd = ordered.iterator.flatMap(_.results.hrdScore.flatMap(_.interpretation)).take(1).toList.headOption
    val msiValues =
      record
        .msiFindings
        .toList
        .flatten
        .map(_.interpretation.code.value)
        .flatMap {
          case code
              if code == MSI.Interpretation.MSIHigh.toString || code == MSI.Interpretation.MMRDeficient.toString =>
            Some("unstable")
          case code
              if code == MSI.Interpretation.MSS.toString || code == MSI.Interpretation.MMRProficient.toString =>
            Some("stable")
          case code if code == MSI.Interpretation.MSILow.toString =>
            Some("msi-low")
          case _ =>
            None
        }
        .toSet
    val msi = List("unstable","msi-low","stable").find(msiValues)
    val drugs = therapies(record)
      .filterNot(_.status.code.value == Therapy.Status.NotDone.toString)
      .flatMap(_.medication.toList.flatten)
      .filter(_.system == atcSystem)
      .map(coding => Coded(upper(coding.code.value),coded(coding).display))
      .groupBy(_.code)
      .toVector
      .sortBy { case (code,_) =>
        code
      }
      .map { case (_,codings) =>
        codings.minBy(_.display)
      }
    val ecog = record
      .getPerformanceStatus
      .zipWithIndex
      .sortBy { case (value,index) =>
        (value.effectiveDate.toEpochDay,index)
      }
      .lastOption
      .map { case (status,_) =>
        status
      }
    val entity = entityCode(record)
    // Merge by canonical feature identity even when duplicate reports disagree on cDNA evidence.
    // Earliest matching group in the role table wins, independently of report order.
    val molecular = (simple ++ copyNumber ++ fusions)
      .groupBy(value => (value.gene,value.kind.toString,value.allele))
      .values
      .map { features =>
        val groups = resources.roleTable.genes.get(features.head.gene).toList.flatMap(_.alleleGroups).map(_.id)
        features.minBy(value => value.alleleGroup.map(groups.indexOf).getOrElse(Int.MaxValue))
      }
      .toVector
      .sortBy(value => (value.gene,value.kind.toString,value.allele))
    MTBRepr(
      Some(entity),
      molecular,
      unscored
        .distinct
        .sortBy(value => (value.gene,value.kind.toString,value.allele.getOrElse("")))
        .toIndexedSeq,
      List("tmb" -> tmb.map(_.code.value),"msi" -> msi,"hrd" -> hrd.map(_.code.value))
        .collect { case (kind,Some(variant)) =>
          kind -> variant
        }
        .toMap,
      drugs,
      Some(age(record)),
      Some(record.patient.gender.code.value).filter(
        Set(Gender.Male.toString,Gender.Female.toString,Gender.Other.toString)
      ),
      ecog.flatMap(_.value.code.value.toIntOption).filter(value => value >= minimumEcog && value <= maximumEcog),
      reports.nonEmpty,
      Some(coded(record.patient.gender).display),
      ecog.map(value => coded(value.value).display),
      List("tmb" -> tmb.flatMap(_.display),"hrd" -> hrd.flatMap(_.display))
        .collect { case (key,Some(value)) =>
          key -> value
        }
        .toMap,
      cosmic
    )
  }
}

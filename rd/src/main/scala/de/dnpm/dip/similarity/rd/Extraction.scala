package de.dnpm.dip.similarity.rd


import de.dnpm.dip.coding.Coding
import de.dnpm.dip.coding.icd.ICD10GM
import de.dnpm.dip.rd.model.{
  ACMG,
  AlphaIDSE,
  Orphanet,
  RDDiagnosis => ModelDiagnosis,
  RDPatientRecord,
  SmallVariant,
  Variant
}
import de.dnpm.dip.model.Gender
import java.util.regex.Matcher
import play.api.libs.json.Json
import RDScoringConstants._
import de.dnpm.dip.similarity.core.{
  Coded,
  Scoring
}
import java.time.YearMonth
import java.time.temporal.ChronoUnit
import java.util.Locale

/** Record extraction shared by the adapter and metric; no cohort or request state. */
private[rd] object Extraction
{
  val ordering: Ordering[String] = Scoring.codePointOrdering


  private val statusOrder = {
    Vector(
      ModelDiagnosis.VerificationStatus.Confirmed,
      ModelDiagnosis.VerificationStatus.Partial,
      ModelDiagnosis.VerificationStatus.Provisional,
      ModelDiagnosis.VerificationStatus.Unconfirmed
    ).map(_.toString)
  }


  def mainStatus(diagnoses: IndexedSeq[RDDiagnosis]): Option[Coded] =
    diagnoses
      .map(_.verificationStatus)
      .sortBy { status =>
        val rank = statusOrder.indexOf(status.code)
        if (rank < 0)
          Int.MaxValue
        else
          rank
      }
      .headOption


  def coded[S](coding: Coding[S]): Coded =
    Coded(
      coding.code.value,
      coding.display.filter(_.trim.nonEmpty).getOrElse(coding.code.value)
    )


  // Amendment A10: no HGNC resolution; a record without a display contributes its code as the symbol.
  def symbol[S](coding: Coding[S]): String =
    coding
      .display
      .filter(_.trim.nonEmpty)
      .getOrElse(coding.code.value)
      .trim
      .toUpperCase(Locale.ROOT)


  def cdna(change: String): Option[String] =
    Option(change.substring(change.lastIndexOf(':') + 1).trim).filter(
      _.nonEmpty
    )


  private val aminoAcids = Map(
    "Ala" -> "A",
    "Arg" -> "R",
    "Asn" -> "N",
    "Asp" -> "D",
    "Cys" -> "C",
    "Gln" -> "Q",
    "Glu" -> "E",
    "Gly" -> "G",
    "His" -> "H",
    "Ile" -> "I",
    "Leu" -> "L",
    "Lys" -> "K",
    "Met" -> "M",
    "Phe" -> "F",
    "Pro" -> "P",
    "Ser" -> "S",
    "Thr" -> "T",
    "Trp" -> "W",
    "Tyr" -> "Y",
    "Val" -> "V",
    "Sec" -> "U",
    "Pyl" -> "O",
    "Xaa" -> "X",
    "Ter" -> "*"
  )


  def protein(change: String): Option[String] = {
    val bare = change.substring(change.lastIndexOf(':') + 1).stripPrefix("p.").replace("(","").replace(")","")
    val normalized =
      "[A-Z][a-z]{2}"
        .r
        .replaceAllIn(
          bare,
          matched => Matcher.quoteReplacement(aminoAcids.getOrElse(matched.matched,matched.matched))
        )
        .trim
    Option(normalized).filter(_.nonEmpty)
  }


  private def variantKey(variant: GenotypeVariant): (String,String,String,String,String) =
    (
      variant.alleleKey,
      variant.proteinChange.getOrElse(""),
      variant.zygosity.map(_.code).getOrElse(""),
      variant.acmgClass.map(_.code).getOrElse(""),
      variant.modeOfInheritance.map(_.code).getOrElse("")
    )


  private val diagnosisSystems = Map(
    Coding.System[Orphanet].uri.toString -> DiagnosisSystem.ORPHANET,
    Coding.System[ICD10GM].uri.toString -> DiagnosisSystem.ICD10GM,
    Coding.System[AlphaIDSE].uri.toString -> DiagnosisSystem.ALPHA_ID_SE
  )


  def diagnoses(record: RDPatientRecord): IndexedSeq[RDDiagnosis] =
    record
      .diagnoses
      .toList
      .map { diagnosis =>
        val codes =
          diagnosis
            .codes
            .toList
            .flatMap { coding =>
              diagnosisSystems
                .get(coding.system.toString)
                .map { system =>
                  val code =
                    if (system == DiagnosisSystem.ORPHANET)
                      "ORPHA:" + coding.code.value.trim.stripPrefix("ORPHA:")
                    else
                      coding.code.value
                  DiagnosisCode(system,code,coding.display.filter(_.trim.nonEmpty).getOrElse(code))
                }
            }
            .distinct
            .sortBy(coding => (coding.system.toString,coding.code,coding.display))(
              Ordering.Tuple3(ordering,ordering,ordering)
            )
            .toIndexedSeq
        RDDiagnosis(codes,coded(diagnosis.verificationStatus))
      }
      .sortBy(diagnosis => (diagnosis.verificationStatus.code,diagnosis.codes.map(_.code).mkString("|")))(
        Ordering.Tuple2(ordering,ordering)
      )
      .toIndexedSeq


  def ageBand(record: RDPatientRecord): Option[String] =
    record
      .diagnoses
      .toList
      .flatMap(_.onsetDate)
      .sortBy(_.toString)
      .headOption
      .map { onset =>
        val months = ChronoUnit.MONTHS.between(YearMonth.from(record.patient.birthDate),onset)
        if (months < InfantMonths)
          AgeBand.Band0.toString
        else if (months < PreschoolMonths)
          AgeBand.Band1.toString
        else if (months < ChildhoodMonths)
          AgeBand.Band2.toString
        else if (months < AdolescentMonths)
          AgeBand.Band3.toString
        else if (months < AdultMonths)
          AgeBand.Band4.toString
        else
          AgeBand.Band5.toString
      }


  def sex(record: RDPatientRecord): Option[String] =
    Some(record.patient.gender.code.value).filter(
      Set(Gender.Male,Gender.Female,Gender.Other).map(_.toString)
    )


  // Scoring specification 4.3.1: ACMG 3–5 or candidate, never incidental; allele key is normalized cDNA or -.
  def genotype(record: RDPatientRecord): IndexedSeq[RDGenotypeFeature] = {
    // X-linked disorders are scored as recessive until the model distinguishes them.
    val modes = Map(
      Variant.ModeOfInheritance.Dominant.toString -> InheritanceMode.AD,
      Variant.ModeOfInheritance.Recessive.toString -> InheritanceMode.AR,
      Variant.ModeOfInheritance.Xlinked.toString -> InheritanceMode.XLR,
      Variant.ModeOfInheritance.Mitochondrial.toString -> InheritanceMode.MT,
      Variant.ModeOfInheritance.Unclear.toString -> InheritanceMode.OTHER
    )
    val pairs = record
      .getNgsReports
      .flatMap(_.variants)
      .flatMap { variant =>
        val genes = variant.genes.toList.flatten.map(symbol(_)).distinct.sorted(ordering)
        val usable =
          !variant.significance.exists(_.code.value == Variant.Significance.Incidental.toString) &&
            (variant
              .acmgClass
              .exists(coding =>
                Set(ACMG.Class.Three,ACMG.Class.Four,ACMG.Class.Five).map(_.toString)(coding.code.value)
              ) || variant.significance.exists(_.code.value == Variant.Significance.Candidate.toString))
        val broad = !variant.isInstanceOf[SmallVariant] && genes.size > MaxStructuralVariantGenes
        if (!usable || broad)
          Nil
        else
          genes.map { gene =>
            val allele = variant.cDNAChange.flatMap(coding => cdna(coding.value)).getOrElse("-")
            variant.id.value ->
              GenotypeVariant(
                "ge:" + gene + "|" + allele,
                gene,
                allele,
                variant.cDNAChange.flatMap(coding => cdna(coding.value)),
                variant.proteinChange.flatMap(coding => protein(coding.value)),
                variant.zygosity.map(coded(_)),
                variant.acmgClass.map(coded(_)),
                variant.modeOfInheritance.map(coded(_)),
                variant.modeOfInheritance.flatMap(coding => modes.get(coding.code.value))
              )
          }
      }
    pairs
      .groupBy { case (_,variant) =>
        (variant.gene,variant.alleleKey)
      }
      .toIndexedSeq
      .sortBy(_._1)(Ordering.Tuple2(ordering,ordering))
      .map { case ((gene,allele),geneVariants) =>
        val variants =
          geneVariants
            .map(_._2)
            .distinct
            .sortBy(variant => (variantKey(variant),Json.stringify(Json.toJson(variant))))(
              Ordering.Tuple2(Ordering.Tuple5(ordering,ordering,ordering,ordering,ordering),ordering)
            )
            .toIndexedSeq
        RDGenotypeFeature(gene,allele,variants,variants.flatMap(_.mode).toSet)
      }
  }


  def solved(diagnoses: IndexedSeq[RDDiagnosis]): Boolean =
    diagnoses.exists(diagnosis =>
      Set(
        ModelDiagnosis.VerificationStatus.Confirmed,
        ModelDiagnosis.VerificationStatus.Partial,
        ModelDiagnosis.VerificationStatus.Provisional
      ).map(_.toString)(diagnosis.verificationStatus.code)
    )


  // Amendment A7: diagnosis matching is Orphanet-only; records with only ICD-10/Alpha-ID are not assessable.
  def diagnosisCodes(diagnoses: IndexedSeq[RDDiagnosis]): IndexedSeq[Coded] =
    diagnoses
      .filter(diagnosis =>
        Set(
          ModelDiagnosis.VerificationStatus.Confirmed,
          ModelDiagnosis.VerificationStatus.Partial,
          ModelDiagnosis.VerificationStatus.Provisional
        ).map(_.toString)(diagnosis.verificationStatus.code)
      )
      .flatMap(_.codes)
      .filter(_.system == DiagnosisSystem.ORPHANET)
      .map(coding => Coded(coding.code,coding.display))
      .groupBy(_.code)
      .toIndexedSeq
      .sortBy(_._1)(ordering)
      .map(_._2.minBy(_.display)(ordering))
}

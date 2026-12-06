package de.dnpm.dip.similarity.mtb


import play.api.libs.json._

/** Scored alteration kinds and their German display labels (scoring specification 3.2.1). */
object MolecularKind extends Enumeration
{
  val SNV = Value("SNV")
  val RESISTANCE = Value("RESISTANCE")
  val CNV_AMP = Value("CNV_AMP")
  val CNV_LOSS = Value("CNV_LOSS")
  val FUSION = Value("FUSION")
  val display = Map(
    SNV -> "SNV",
    RESISTANCE -> "Resistenzvariante",
    CNV_AMP -> "Amplifikation",
    CNV_LOSS -> "Verlust",
    FUSION -> "Fusion"
  )
  implicit val format: Format[Value] =
    Json.formatEnum(this)
}
/** Finding kinds shown as context without contributing to molecular scoring. */
object UnscoredKind extends Enumeration
{
  val VUS = Value("VUS")
  val CNV_LOW_GAIN = Value("CNV_LOW_GAIN")
  val display = Map(VUS -> "VUS",CNV_LOW_GAIN -> "Low-Level-Gain")
  implicit val format: Format[Value] =
    Json.formatEnum(this)
}
/** Molecular matching algorithms permitted by scoring specification 3.2.4. */
object Matching extends Enumeration
{
  val greedy = Value("greedy")
  val exact = Value("exact") // The scoring specification permits exact molecular matching.
  implicit val format: Format[Value] =
    Json.formatEnum(this)
}
/** Exact ATC or level-four grouping for therapy comparisons (scoring specification 3.4). */
object TherapyGranularity extends Enumeration
{
  val EXACT = Value("EXACT")
  val ATC4 = Value("ATC4")
  implicit val format: Format[Value] =
    Json.formatEnum(this)
}
/** Scored biomarker classes and their display labels (scoring specification 3.3). */
object BiomarkerKey extends Enumeration
{
  val tmb = Value("tmb")
  val msi = Value("msi")
  val hrd = Value("hrd")
  val display = Map(tmb -> "TMB",msi -> "MSI",hrd -> "HRD")
  val definingDisplay = Map(tmb -> "TMB hoch",msi -> "MSI instabil",hrd -> "HRD hoch")
  implicit val format: Format[Value] =
    Json.formatEnum(this)
}
/** Age, sex and ECOG comparison keys (scoring specification 3.5). */
object ClinicalKey extends Enumeration
{
  val age = Value("age")
  val sex = Value("sex")
  val ecog = Value("ecog")
  val display = Map(age -> "Alter bei Diagnose",sex -> "Geschlecht",ecog -> "ECOG")
  val reasonDisplay = Map(age -> "Alter",sex -> "Geschlecht",ecog -> "ECOG")
  implicit val format: Format[Value] =
    Json.formatEnum(this)
}
/** Onset-age bands retained for shared summary transport; unused by MTB scoring. */
object AgeBand extends Enumeration
{
  val Band0 = Value("0-1")
  val Band1 = Value("1-5")
  val Band2 = Value("6-12")
  val Band3 = Value("13-17")
  val Band4 = Value("18-39")
  val Band5 = Value("40+")
  implicit val format: Format[Value] =
    Json.formatEnum(this)
}
/** Diagnosis systems retained for shared summary transport; unused by MTB entity scoring. */
object DiagnosisSystem extends Enumeration
{
  val ORPHANET = Value("ORPHANET")
  val ICD10GM = Value("ICD10GM")
  val ALPHA_ID_SE = Value("ALPHA_ID_SE")
  implicit val format: Format[Value] =
    Json.formatEnum(this)
}

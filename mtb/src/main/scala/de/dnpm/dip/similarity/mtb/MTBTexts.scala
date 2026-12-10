package de.dnpm.dip.similarity.mtb


private[mtb] object MTBTexts
{
  def sameCode(
    code: String
  ): String =
    s"gleicher ICD-10-Code ($code)"
  def sameCategory(
    code: String
  ): String =
    s"gleicher Dreisteller ($code)"
  def fusionDriver(
    gene: String,
    query: String,
    candidate: String
  ): String =
    s"gleiches Fusions-Treibergen $gene ($query – $candidate)"
  def sameVariant(
    feature: String
  ): String =
    s"gleiche Variante $feature"
  def sameAlleleGroup(
    gene: String,
    group: String
  ): String =
    s"gleiche Allelgruppe $gene $group"
  def sameGene(
    gene: String
  ): String =
    s"gleiches Gen $gene"
  def samePathway(
    query: String,
    candidate: String
  ): String =
    s"gleicher Signalweg ($query – $candidate)"
  val years = " Jahre"
  val noScoredVariants = "Beim Indexpatienten liegen keine bewertbaren molekularen Veränderungen vor."
  val relaxedWarning = "Die Entität wird nicht berücksichtigt: „hoch“ setzt jetzt keine passende Entität voraus."
  val noQueryData = "Keine Angaben beim Indexpatienten."
  val noQueryTherapy = "Beim Indexpatienten ist keine begonnene Therapie dokumentiert; verglichen werden nur begonnene Therapien, nicht Empfehlungen."
  val allIgnored = "Alle Merkmale des Indexpatienten in dieser Modalität sind ignoriert oder abgeschaltet."
  val ignoredEntity = "; Entität wird nicht berücksichtigt"
  val entityPrefix = "; Entität "
  val definingBiomarker = "gemeinsamer definierender Biomarker "
  val concordantEntity = "passende Entität: "
  val sharedTherapy = "gemeinsame Therapie "
  val similarClinical = "sehr ähnliche Klinik ("
  val noRule = "keine Regel erfüllt"
  val noCandidateReport = "Kein NGS-Befund beim Kandidaten."
  val noCandidateData = "Keine vergleichbaren Angaben beim Kandidaten."
  val sameCodeRelation = "gleicher ICD-10-Code"
  val sameCategoryRelation = "gleicher Dreisteller"
  val sameBlockRelation = "gleicher ICD-10-Block"
  val differentEntity = "andere Entität"
  val rungNotAccepted = "Übereinstimmung liegt außerhalb der gewählten Granularität."
  val entityConcordant = "Entität passt (gleicher ICD-10-Code oder gleicher Dreisteller)."
  val sameResistanceVariant = "gleiche Resistenzvariante"
  val sameResistanceGene = "gleiches Gen (Resistenzvarianten)"
  val fusionDriverRelation = "gleiches Fusions-Treibergen"
  val sameVariantRelation = "gleiche Variante"
  val sameAlleleGroupRelation = "gleiche Allelgruppe"
  val sameGeneRelation = "gleiches Gen"
  val samePathwayRelation = "gleicher Signalweg"
  val notScored = " (nicht gewertet)"
  val unscored = "nicht bewertet"
  val sameDrug = "gleicher Wirkstoff"
  val sameDrugClass = "gleiche ATC-Gruppe"
  val definingShared = "Gemeinsamer definierender Biomarker: "
  val legend =
    "●●● hoch: gleiche Variante, gleiche Allelgruppe oder gleiches Fusions-Treibergen bei passender Entität. ●●○ mittel: gleiches Gen oder gemeinsamer definierender Biomarker. ●○○ gering: gleicher Signalweg, passende Entität, gemeinsame Therapie oder sehr ähnliche Klinik."
  val relaxedLegend =
    "●●● hoch: gleiche Variante, gleiche Allelgruppe oder gleiches Fusions-Treibergen (Entität wird nicht berücksichtigt). ●●○ mittel: gleiches Gen oder gemeinsamer definierender Biomarker. ●○○ gering: gleicher Signalweg, passende Entität, gemeinsame Therapie oder sehr ähnliche Klinik."
  val msiDisplays = Map("stable" -> "Stabil","msi-low" -> "MSI-low","unstable" -> "Instabil")
  val recistDisplays = Map(
    "CR" -> "komplette Remission",
    "PR" -> "partielle Remission",
    "SD" -> "stabile Erkrankung",
    "PD" -> "progrediente Erkrankung",
    "MR" -> "geringes Ansprechen",
    "NA" -> "nicht auswertbar",
    "NYA" -> "noch nicht auswertbar"
  )
}

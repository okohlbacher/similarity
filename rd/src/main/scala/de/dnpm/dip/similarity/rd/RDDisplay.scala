package de.dnpm.dip.similarity.rd


private[rd] object RDDisplay
{
  val AlleMerkmaleDesIndexpatientenInDieserModalitat =
    "Alle Merkmale des Indexpatienten in dieser Modalität sind ignoriert oder abgeschaltet."


  val DieDiagnoseDesIndexpatientenIstNichtGesichert =
    "Die Diagnose des Indexpatienten ist nicht gesichert und wird nicht verglichen."


  val ErbgangAutosomalRezessivOderXChromosomalBiallelischer =
    "Erbgang autosomal-rezessiv oder X-chromosomal: biallelischer Status erforderlich."


  val ErbgangNichtVereinbar = "; Erbgang nicht vereinbar"


  val ErbgangNichtVereinbarBiallelischerStatusNichtAuf =
    "Erbgang nicht vereinbar: biallelischer Status nicht auf beiden Seiten belegt."


  val FalleMitOffenerDiagnose = "Fälle mit offener Diagnose"


  val FalleMitVerdachtsDiagnose = "Fälle mit (Verdachts-)Diagnose"


  val GemeinsamerOberbegriff = "gemeinsamer Oberbegriff: "


  val GemeinsamesGen = "gemeinsames Gen "


  val Geschlecht = "Geschlecht"


  val GleicheDiagnose = "gleiche Diagnose"


  val GleicheVariante = "gleiche Variante"


  val GleicherTerm = "gleicher Term"


  val GleichesGen = "gleiches Gen"


  val HochKompatiblesGemeinsamesGenUndMindestensMittlere =
    "●●● hoch: kompatibles gemeinsames Gen und mindestens mittlere Phänotyp-Evidenz. ●●○ mittel: kompatibles gemeinsames Gen. ●○○ gering: gemeinsames Gen ohne kompatiblen Erbgang."


  val HochStarkePhanotypEvidenzUndKompatiblesGemeinsames =
    "●●● hoch: starke Phänotyp-Evidenz und kompatibles gemeinsames Gen. ●●○ mittel: mittlere Phänotyp-Evidenz mit gemeinsamem Gen oder starke Phänotyp-Evidenz. ●○○ gering: schwache Phänotyp-Evidenz oder gemeinsames Gen."


  val KeinGemeinsamerOberbegriff = "kein gemeinsamer Oberbegriff"


  val KeinGemeinsamesGenInnerhalbDerGewahltenUbereinstimmungsstufe =
    "Kein gemeinsames Gen innerhalb der gewählten Übereinstimmungsstufe."


  val Keine = "keine"


  val KeineRegelErfullt = "keine Regel erfüllt"


  val MindestensEinBegriffIstAufNichtBerucksichtigt =
    " Mindestens ein Begriff ist auf „nicht berücksichtigt“ gesetzt."


  val MindestensEineBestatigteTeilweiseBestatigteOderVorlaufige =
    "Mindestens eine bestätigte, teilweise bestätigte oder vorläufige Diagnose."


  val MindestensEineNichtBestatigteTeilweiseBestatigteOder =
    "Mindestens eine nicht bestätigte, teilweise bestätigte oder vorläufige Diagnose. Teilweise bestätigte und vorläufige Fälle gehören zu beiden Gruppen."


  val Mittel = "mittel"


  val NurTermeOhneInformationsgehaltKeinVergleichMoglich =
    "Nur Terme ohne Informationsgehalt; kein Vergleich möglich."


  val PhanotypEvidenz = "Phänotyp-Evidenz "


  val PhanotypUbereinstimmungGegenuberZufall = "Phänotyp-Übereinstimmung gegenüber Zufall"


  val Schwach = "schwach"


  val Stark = "stark"


  val WahlenSieMindestensEineFallgruppe = "Wählen Sie mindestens eine Fallgruppe."


  val WeiteresGemeinsamesGen = "weiteres gemeinsames Gen"


  val UnknownTerms = "Unbekannte HPO-Begriffe wurden ignoriert."


  val CandidateMoreSpecific = "Kandidat mit spezifischerem Term"


  val CandidateMoreGeneral = "Kandidat mit allgemeinerem Term"




  val VerificationStatus = "Verifikationsstatus des Vergleichsfalls"


  val OnsetAge = "Altersgruppe bei Erstmanifestation"


  val NoQueryData = "Keine Angaben beim Indexpatienten."
  val NurEntfernterOberbegriff = "nur entfernter Oberbegriff: "


  val NoCandidateData = "Keine vergleichbaren Angaben beim Kandidaten."


  def lowSpecificity(count: Int): String =
    s"Nur $count Phänotyp-Begriffe werden verglichen – die Ergebnisse sind wenig aussagekräftig."
}

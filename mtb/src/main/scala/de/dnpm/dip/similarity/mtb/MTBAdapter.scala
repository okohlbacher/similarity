package de.dnpm.dip.similarity.mtb


import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.similarity.core._
import play.api.libs.json._

/** Adapter index entry with a patient id, display summary and overview facts. */
final case class MTBEntry
(
  patientId: String,
  summary: MTBSummary,
  facts: MTBOverviewFacts
)
/** Record-derived recommendation, therapy and response facts for aggregate overviews. */
final case class MTBOverviewFacts
(
  withRecommendation: Boolean,
  therapyStarted: Boolean,
  bestResponse: Option[String]
)

/** Adapter owns record summaries, overview facts and eligibility only. */
final class MTBAdapter extends UseCaseAdapter[MTBPatientRecord,MTBEntry]
{
  val useCase = "MTB"
  def patientId(
    record: MTBPatientRecord
  ): String =
    record.patient.id.value
  def entry(
    record: MTBPatientRecord
  ): MTBEntry =
    MTBSummaries.entry(record)
  def summary(
    entry: MTBEntry
  ): JsObject =
    Json.toJsObject(entry.summary)
  def overview(
    hits: IndexedSeq[MTBEntry]
  ): JsObject =
    MTBSummaries.overview(hits)
  val filters: Seq[ParameterSpec] = Seq.empty
  val constraints: Seq[Constraint] = Seq.empty
  def admits(
    candidate: MTBEntry,
    query: MTBEntry,
    values: Map[String,JsValue]
  ): Boolean =
    true
}

/** Indexed entity, sorted findings, biomarkers, drugs, clinical values, NGS availability and recorded displays. */
final case class MTBRepr
(
  entity: Option[Coded],
  molecular: IndexedSeq[MolecularFeature],
  unscored: IndexedSeq[UnscoredFeature],
  biomarkers: Map[String,String],
  drugs: IndexedSeq[Coded],
  ageYears: Option[Double],
  sex: Option[String],
  ecog: Option[Int],
  hasNgsReport: Boolean,
  sexDisplay: Option[String] = None,
  ecogDisplay: Option[String] = None,
  biomarkerDisplays: Map[String,String] = Map.empty,
  // Molecular feature ids with a COSMIC identifier (PM4Onco driver evidence).
  cosmic: Set[String] = Set.empty
)
{
  // Extraction always supplies entity because the model requires a main diagnosis (scoring specification 1.3).
  // FeatureRefs are rebuilt per call; four cached maps below trade per-record memory for cheaper candidate scans.
  // Biomarker/clinical maps have at most three entries each; two drug maps retain O(drugs) keys and references.
  private[mtb] def entityRef: Option[FeatureRef] =
    entity.map(feature =>
      FeatureRef(Some("ent"),feature.display,Some(feature.code),None)
    )
  private[mtb] def molecularRefs: Map[MolecularFeature,FeatureRef] =
    molecular.map(feature => feature -> MTBScoring.ref(feature)).toMap
  private[mtb] def unscoredRefs: IndexedSeq[FeatureRef] =
    unscored.map(feature =>
      FeatureRef(
        None,
        feature.gene + feature.allele.fold("")(" " + _),
        None,
        Some(UnscoredKind.display(feature.kind))
      )
    )
  private[mtb] val biomarkerCodes: Map[String,Coded] = biomarkers.map { case (key,code) =>
    key -> MTBScoring.biomarker(key,code,biomarkerDisplays.get(key))
  }
  private[mtb] val clinicalCodes: Map[String,Option[Coded]] =
    ClinicalKey.values.toVector.map(_.toString).map(key => key -> MTBScoring.clinical(this,key)).toMap
  private[mtb] val exactDrugs: Map[String,IndexedSeq[Coded]] =
    drugs
      .groupBy(feature => MTBScoring.drugKey(feature.code,TherapyGranularity.EXACT))
      .view
      .mapValues(_.sortBy(_.code))
      .toMap
  private[mtb] val atc4Drugs: Map[String,IndexedSeq[Coded]] =
    drugs
      .groupBy(feature => MTBScoring.drugKey(feature.code,TherapyGranularity.ATC4))
      .view
      .mapValues(_.sortBy(_.code))
      .toMap
  private[mtb] def exactDrugRefs: Map[String,FeatureRef] =
    exactDrugs.map { case (code,drugs) =>
      code -> FeatureRef(Some("ther:" + code),drugs.head.display,Some(code),None)
    }
  private[mtb] def atc4DrugRefs: Map[String,FeatureRef] =
    atc4Drugs.map { case (code,drugs) =>
      code -> MTBScoring.atc4Ref(code,drugs)
    }
}

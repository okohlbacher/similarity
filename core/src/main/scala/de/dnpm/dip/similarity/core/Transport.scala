package de.dnpm.dip.similarity.core


import play.api.libs.json._
import JsonSupport._
import scala.collection.immutable.SeqMap


final case class Coded
(
  code: String,
  display: String
)
object Coded
{
  implicit val format: OFormat[Coded] = withNulls.format[Coded]
}

final case class Limits
(
  maxLimit: Int = 200,
  defaultLimit: Int = 50
)
object Limits
{
  implicit val format: OFormat[Limits] = withNulls.format[Limits]
}

final case class SimilarityConfig
(
  contract: String,
  useCase: UseCase.Value,
  defaultMetric: String,
  metrics: IndexedSeq[MetricDescriptor],
  filters: IndexedSeq[ParameterSpec],
  filterConstraints: IndexedSeq[Constraint],
  limits: Limits
)
object SimilarityConfig
{
  implicit val format: OFormat[SimilarityConfig] = withNulls.format[SimilarityConfig]
}

final case class IndexPatientView
(
  contract: String,
  useCase: UseCase.Value,
  patientId: String,
  metric: String,
  resources: SeqMap[String,String],
  defaultPreset: String,
  request: EffectiveProfile,
  presetFeatureStates: SeqMap[String,SeqMap[String,FeatureState.Value]],
  queryFeatures: IndexedSeq[QueryFeatureView],
  queryAssessable: SeqMap[String,Boolean],
  labelLegend: Option[String],
  warnings: IndexedSeq[Warning],
  patient: JsObject
)
object IndexPatientView
{
  implicit val format: OFormat[IndexPatientView] = withNulls.format[IndexPatientView]
}

final case class EffectiveProfile
(
  metric: String,
  preset: String,
  parameters: SeqMap[String,JsValue],
  featureStates: SeqMap[String,FeatureState.Value],
  minLabel: String,
  limit: Int
)
object EffectiveProfile
{
  implicit val format: OFormat[EffectiveProfile] = withNulls.format[EffectiveProfile]
}

final case class QueryFeatureView
(
  id: String,
  modality: Option[String],
  display: String,
  group: Option[String],
  state: FeatureState.Value,
  active: Boolean,
  settable: Boolean,
  extra: Option[JsObject]
)
object QueryFeatureView
{
  implicit val format: OFormat[QueryFeatureView] = withNulls.format[QueryFeatureView]
}

final case class Warning
(
  code: String,
  text: String,
  items: List[String]
)
object Warning
{
  implicit val format: OFormat[Warning] = withNulls.format[Warning]
}

final case class SearchRequest
(
  contract: String,
  useCase: UseCase.Value,
  indexPatientId: String,
  metric: Option[String],
  preset: Option[String],
  parameters: Map[String,JsValue],
  featureStates: Option[Map[String,FeatureState.Value]],
  minLabel: Option[String],
  limit: Option[Int]
)
object SearchRequest
{
  implicit val format: OFormat[SearchRequest] = Json.format[SearchRequest]
}

final case class ExplanationRequest
(
  search: SearchRequest,
  rerank: Map[String,JsValue],
  patientId: String
)
object ExplanationRequest
{
  implicit val format: OFormat[ExplanationRequest] = OFormat(
    Reads(json =>
      for {
        search <- json.validate[SearchRequest]
        rerank <- (json \ "rerank")
          .validate[Map[String,JsValue]]
        patientId <- (json \ "patientId")
          .validate[String]
      } yield ExplanationRequest(search,rerank,patientId)
    ),
    OWrites[ExplanationRequest](r =>
      SearchRequest.format.writes(r.search) ++ Json.obj("rerank" -> r.rerank,"patientId" -> r.patientId)
    )
  )
  def of(
    s: SearchRequest,
    rerank: Map[String,JsValue],
    patientId: String
  ): ExplanationRequest =
    ExplanationRequest(s,rerank,patientId)
}
final case class ExplanationResult
(
  contract: String,
  useCase: UseCase.Value,
  indexPatientId: String,
  metric: String,
  request: EffectiveProfile,
  row: Row
)
object ExplanationResult
{
  implicit val format: OFormat[ExplanationResult] = withNulls.format[ExplanationResult]
}

final case class SearchResult
(
  contract: String,
  useCase: UseCase.Value,
  indexPatientId: String,
  metric: String,
  resources: SeqMap[String,String],
  request: EffectiveProfile,
  queryFeatures: IndexedSeq[QueryFeatureView],
  queryAssessable: SeqMap[String,Boolean],
  labelLegend: Option[String],
  counts: Counts,
  overview: Option[JsObject],
  pool: Option[Pool],
  results: IndexedSeq[CompactRow],
  warnings: IndexedSeq[Warning]
)
object SearchResult
{
  implicit val format: OFormat[SearchResult] = withNulls.format[SearchResult]
}

final case class Counts
(
  checked: Int,
  eligible: Option[Int],
  returned: Int,
  byLabel: Option[SeqMap[String,Int]]
)
object Counts
{
  implicit val format: OFormat[Counts] = withNulls.format[Counts]
}

final case class Pool
(
  entries: IndexedSeq[CompactRow],
  outsideByLabel: SeqMap[String,Int],
  aggregation: Option[JsObject]
)
object Pool
{
  implicit val format: OFormat[Pool] = withNulls.format[Pool]
}

final case class WeightedSumPool
(
  scoreListSize: Int,
  lists: IndexedSeq[PoolList]
)
object WeightedSumPool
{
  implicit val format: OFormat[WeightedSumPool] = withNulls.format[WeightedSumPool]
}

final case class PoolList
(
  modality: String,
  size: Option[Int],
  tau: Option[Double],
  tieOverflow: Option[Int]
)
object PoolList
{
  implicit val format: OFormat[PoolList] = withNulls.format[PoolList]
}

final case class Row
(
  patientId: String,
  rank: Int,
  label: String,
  S: Double,
  C: Option[Double],
  explanation: Option[Explanation],
  modalities: IndexedSeq[ModalityResult],
  summary: JsObject
)
object Row
{
  implicit val format: OFormat[Row] = withNulls.format[Row]
}

final case class RowMatch
(
  display: Option[String],
  relation: Option[String],
  tone: RelationTone.Value
)
object RowMatch
{
  implicit val format: OFormat[RowMatch] = withNulls.format[RowMatch]
}
final case class RowFact
(
  label: String,
  query: Option[String],
  candidate: Option[String]
)
object RowFact
{
  implicit val format: OFormat[RowFact] = withNulls.format[RowFact]
}
final case class RowNote
(
  text: String,
  tone: NoteTone.Value
)
object RowNote
{
  implicit val format: OFormat[RowNote] = withNulls.format[RowNote]
}
final case class RowItems
(
  matches: IndexedSeq[RowMatch],
  facts: IndexedSeq[RowFact],
  notes: IndexedSeq[RowNote]
)
object RowItems
{
  implicit val format: OFormat[RowItems] = withNulls.format[RowItems]
  def of(
    e: Explanation
  ): RowItems =
    RowItems(
      e.matches.filter(_.inRow)
        .map { m =>
          // The row describes the matched case: its own value first, the index value only when it differs.
          val differs = m.query.nonEmpty && m.candidate.nonEmpty && m.query.map(_.display) != m.candidate.map(_.display)
          val tone = m.relation.map(_.tone).getOrElse(RelationTone.NONE)
          RowMatch(
            m.candidate.orElse(m.query)
              .map(_.display),
            m.relation.map(_.text + (if (differs) " (Index: " + m.query.get.display + ")" else "")),
            // "=" (EXACT) only for identical values
            if (differs && tone == RelationTone.EXACT) RelationTone.PARTIAL else tone
          )
        },
      e.facts.filter(_.inRow)
        .map(f => RowFact(f.label,f.query.map(_.display),f.candidate.map(_.display))),
      e.notes.filter(_.inRow)
        .map(n => RowNote(n.text,n.tone))
    )
}
final case class CompactModalityResult
(
  modality: String,
  s: Option[Double],
  g: Option[Double],
  assessable: Boolean,
  step: Option[Int],
  w: Option[Int],
  contribution: Option[Double],
  rowItems: RowItems
)
object CompactModalityResult
{
  implicit val format: OFormat[CompactModalityResult] = withNulls.format[CompactModalityResult]
}
final case class CompactRow
(
  patientId: String,
  rank: Int,
  label: String,
  S: Double,
  C: Option[Double],
  rowItems: Option[RowItems],
  modalities: IndexedSeq[CompactModalityResult],
  summary: JsObject
)
object CompactRow
{
  implicit val format: OFormat[CompactRow] = withNulls.format[CompactRow]
  def of(
    r: Row
  ): CompactRow =
    CompactRow(
      r.patientId,
      r.rank,
      r.label,
      r.S,
      r.C,
      r.explanation.map(RowItems.of),
      r.modalities.map(m =>
        CompactModalityResult(
          m.modality,
          m.s,
          m.g,
          m.assessable,
          m.step,
          m.w,
          m.contribution,
          RowItems.of(m.explanation)
        )
      ),
      r.summary
    )
}

final case class ModalityResult
(
  modality: String,
  order: Int,
  s: Option[Double],
  g: Option[Double],
  assessable: Boolean,
  step: Option[Int],
  w: Option[Int],
  contribution: Option[Double],
  explanation: Explanation
)
object ModalityResult
{
  implicit val format: OFormat[ModalityResult] = withNulls.format[ModalityResult]
}

final case class Explanation
(
  matches: IndexedSeq[Match],
  facts: IndexedSeq[Fact],
  notes: IndexedSeq[Note],
  extra: Option[JsObject]
)
object Explanation
{
  implicit val format: OFormat[Explanation] = withNulls.format[Explanation]
}

final case class Match
(
  query: Option[FeatureRef],
  candidate: Option[FeatureRef],
  relation: Option[Relation],
  score: Option[Double],
  inRow: Boolean,
  group: Option[String]
)
object Match
{
  implicit val format: OFormat[Match] = withNulls.format[Match]
}

final case class FeatureRef
(
  id: Option[String],
  display: String,
  code: Option[String],
  detail: Option[String]
)
object FeatureRef
{
  implicit val format: OFormat[FeatureRef] = withNulls.format[FeatureRef]
}

final case class Relation
(
  code: String,
  text: String,
  tone: RelationTone.Value,
  level: Option[Int]
)
object Relation
{
  implicit val format: OFormat[Relation] = withNulls.format[Relation]
}

final case class Fact
(
  key: String,
  label: String,
  query: Option[Coded],
  candidate: Option[Coded],
  score: Option[Double],
  used: Boolean,
  inRow: Boolean,
  group: Option[String]
)
object Fact
{
  implicit val format: OFormat[Fact] = withNulls.format[Fact]
}

final case class Note
(
  code: String,
  text: String,
  tone: NoteTone.Value,
  inRow: Boolean,
  group: Option[String]
)
object Note
{
  implicit val format: OFormat[Note] = withNulls.format[Note]
}

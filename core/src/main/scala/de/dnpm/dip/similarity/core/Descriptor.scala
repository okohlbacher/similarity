package de.dnpm.dip.similarity.core


import play.api.libs.json._
import JsonSupport._
import scala.collection.immutable.SeqMap


final case class MetricDescriptor
(
  id: String,
  version: String,
  label: String,
  description: String,
  exhaustive: Boolean,
  modalities: IndexedSeq[Modality],
  modalityScale: ModalityScale,
  parameters: IndexedSeq[ParameterSpec],
  constraints: IndexedSeq[Constraint],
  presets: IndexedSeq[Preset],
  labels: IndexedSeq[Label],
  hitMinRank: Int,
  defaultMinLabel: String,
  aggregation: Aggregation,
  featureStates: FeatureStateSpec,
  resources: SeqMap[String,String]
)
{
  private[core] lazy val rankOf: Map[String,Int] =
    labels.map(l => l.id -> l.rank)
      .toMap
}
object MetricDescriptor
{
  implicit val format: OFormat[MetricDescriptor] = withNulls.format[MetricDescriptor]
}

final case class Modality
(
  id: String,
  label: String,
  icon: String
)
object Modality
{
  implicit val format: OFormat[Modality] = withNulls.format[Modality]
}

final case class ModalityScale
(
  kind: ScaleKind.Value,
  text: Option[String]
)
object ModalityScale
{
  implicit val format: OFormat[ModalityScale] = withNulls.format[ModalityScale]
}

final case class ParameterSpec
(
  id: String,
  kind: String,
  modality: Option[String],
  label: String,
  description: Option[String],
  unit: Option[String],
  options: Option[IndexedSeq[ParameterOption]],
  ordered: Boolean,
  min: Option[Double],
  max: Option[Double],
  step: Option[Double],
  default: JsValue,
  visibility: Visibility.Value,
  enabledWhen: Option[EnabledWhen]
)
object ParameterSpec
{
  implicit val format: OFormat[ParameterSpec] = withNulls.format[ParameterSpec]
}

final case class ParameterOption
(
  value: JsValue,
  label: String
)
object ParameterOption
{
  implicit val format: OFormat[ParameterOption] = withNulls.format[ParameterOption]
}

final case class EnabledWhen
(
  parameter: String,
  notEquals: JsValue
)
object EnabledWhen
{
  implicit val format: OFormat[EnabledWhen] = withNulls.format[EnabledWhen]
}

final case class Constraint
(
  kind: ConstraintKind.Value,
  parameters: IndexedSeq[String],
  text: String
)
object Constraint
{
  implicit val format: OFormat[Constraint] = withNulls.format[Constraint]
}

final case class Preset
(
  id: String,
  label: String,
  sortMode: SortMode.Value,
  values: SeqMap[String,JsValue],
  hasDefaultFeatureStates: Boolean
)
object Preset
{
  implicit val format: OFormat[Preset] = withNulls.format[Preset]
}

final case class Label
(
  id: String,
  rank: Int,
  text: String,
  symbol: String,
  tone: LabelTone.Value
)
object Label
{
  implicit val format: OFormat[Label] = withNulls.format[Label]
}

final case class Aggregation
(
  kind: String,
  stepWeights: Option[IndexedSeq[Int]],
  poolListSize: Option[Int],
  localRerankBlockedBy: IndexedSeq[String]
)
object Aggregation
{
  implicit val format: OFormat[Aggregation] = withNulls.format[Aggregation]
}

final case class FeatureStateSpec
(
  states: IndexedSeq[FeatureState.Value],
  maxMust: Int
)
object FeatureStateSpec
{
  implicit val format: OFormat[FeatureStateSpec] = withNulls.format[FeatureStateSpec]
}

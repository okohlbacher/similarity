package de.dnpm.dip.similarity.core


import play.api.libs.json._


object UseCase extends Enumeration
{
  val MTB,RD = Value
  implicit val format: Format[Value] = Json.formatEnum(this)
}
object SortMode extends Enumeration
{
  val LABEL,SCORE = Value
  implicit val format: Format[Value] = Json.formatEnum(this)
}
object FeatureState extends Enumeration
{
  val ON,MUST,IGNORE = Value
  implicit val format: Format[Value] = Json.formatEnum(this)
}
object Visibility extends Enumeration
{
  val USER,ADVANCED,HIDDEN = Value
  implicit val format: Format[Value] = Json.formatEnum(this)
}
object ScaleKind extends Enumeration
{
  val UNIT_INTERVAL,PERCENTILE,NONE = Value
  implicit val format: Format[Value] = Json.formatEnum(this)
}
object LabelTone extends Enumeration
{
  val NONE,LOW,MEDIUM,HIGH = Value
  implicit val format: Format[Value] = Json.formatEnum(this)
}
object RelationTone extends Enumeration
{
  val EXACT,PARTIAL,NONE,CONFLICT = Value
  implicit val format: Format[Value] = Json.formatEnum(this)
}
object NoteTone extends Enumeration
{
  val INFO,WARN,CONFLICT = Value
  implicit val format: Format[Value] = Json.formatEnum(this)
}
object ConstraintKind extends Enumeration
{
  val AT_LEAST_ONE_TRUE = Value
  implicit val format: Format[Value] = Json.formatEnum(this)
}

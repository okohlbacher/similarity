package de.dnpm.dip.similarity.core


import play.api.libs.json._
import scala.collection.immutable.{
  ListMap,
  SeqMap
}


object Validation
{

  /** Caps response size at 100 issues, counting the omitted-issue summary within that bound. */
  private[core] def limitIssues(
    issues: List[String]
  ): List[String] =
    if (issues.size <= 100)
      issues
    else
      issues.take(99) :+ s"… und ${issues.size - 99} weitere"
  // Check before typed reading so a different version yields Incompatible rather than Invalid.
  val Contract: String = "v0.3"
  val parameterKinds: Set[String] = Set("BOOLEAN","INTEGER","NUMBER","ENUM","WEIGHT_STEP","STRING_LIST")

  /** Gateways must call this before a typed body reader. */
  def readRequest(
    json: JsValue
  ): Either[SimilarityError,SearchRequest] =
    read[SearchRequest](
      json,
      "Ungültige Suchanfrage."
    )
  def readExplanationRequest(
    json: JsValue
  ): Either[SimilarityError,ExplanationRequest] =
    read[ExplanationRequest](
      json,
      "Ungültige Erklärungsanfrage."
    )
  private def read[A: Reads](
    json: JsValue,
    invalid: String
  ): Either[SimilarityError,A] =
    (json \ "contract")
      .asOpt[String] match {
      case None => Left(SimilarityError.Invalid(List("Ein Vertrag als Zeichenkette ist erforderlich.")))
      case Some(c) if c != Contract => Left(SimilarityError.Incompatible(List(Contract)))
      case _ =>
        json.validate[A]
          .asEither
          .left.map(_ => SimilarityError.Invalid(List(invalid)))
    }
  def value(
    parameter: ParameterSpec,
    jsonValue: JsValue
  ): Boolean =
    parameter.kind match {
      case "BOOLEAN" => jsonValue.isInstanceOf[JsBoolean]
      case "INTEGER" | "NUMBER" =>
        jsonValue match {
          case JsNumber(n) =>
            n.toDouble.isFinite && (parameter.kind != "INTEGER" || n.isWhole) &&
            parameter.min.forall(n >= BigDecimal(_)) && parameter.max.forall(n <= BigDecimal(_))
          case _ => false
        }
      case "ENUM" | "WEIGHT_STEP" => parameter.options.exists(_.exists(_.value == jsonValue))
      case "STRING_LIST" =>
        jsonValue match { case JsArray(items) => items.forall(_.isInstanceOf[JsString]); case _ => false }
      case _ => false
    }
  def complete(
    descriptor: MetricDescriptor,
    filters: Seq[ParameterSpec],
    preset: Option[String],
    overrides: Map[String,JsValue]
  ): SeqMap[String,JsValue] = {
    val presetValues = preset.flatMap(id => descriptor.presets.find(_.id == id))
      .map(_.values)
      .getOrElse(SeqMap.empty[String,JsValue])
    ListMap.from((descriptor.parameters ++ filters)
      .map { parameter =>
        val jsonValue = overrides
          .getOrElse(parameter.id,presetValues.getOrElse(parameter.id,parameter.default))
        val normalized =
          if (parameter.kind == "STRING_LIST" && value(parameter,jsonValue))
            Json.toJson(jsonValue.as[List[String]]
              .distinct
              .sorted(Scoring.codePointOrdering))
          else if (
            (parameter.kind == "INTEGER" || parameter.kind == "WEIGHT_STEP") && value(parameter,jsonValue)
          )
            JsNumber(jsonValue.as[BigDecimal]
              .setScale(0))
          else
            jsonValue
        parameter.id -> normalized
      })
  }
  def constraints(
    constraintSpecs: Seq[Constraint],
    values: Map[String,JsValue]
  ): List[String] =
    constraintSpecs.filterNot(_.parameters.exists(id =>
      values.get(id)
        .contains(JsBoolean(true))
    ))
      .map(_.text)
      .toList
  def canonical(
    states: Map[String,FeatureState.Value],
    features: IndexedSeq[QueryFeature]
  ): SeqMap[String,FeatureState.Value] = {
    val ids =
      features.map(_.id)
        .toSet
    ListMap.from(
      states.toSeq
        .filter {
          case (id,state) => ids(id) && state != FeatureState.ON
        }
        .sortBy { case (id,_) => id }(Scoring.codePointOrdering)
    )
  }
}

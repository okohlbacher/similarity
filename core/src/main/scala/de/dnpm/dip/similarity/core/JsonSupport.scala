package de.dnpm.dip.similarity.core


import play.api.libs.json._
import scala.collection.immutable.{
  ListMap,
  SeqMap
}


object JsonSupport
{
  private[core] val withNulls = Json.configured(JsonConfiguration(optionHandlers = OptionHandlers.WritesNull))

  /** Preserves insertion order on reads and writes; import JsonSupport._ for ordered-map formats outside core. */
  implicit def orderedMapFormat[A: Format]: OFormat[SeqMap[String,A]] =
    OFormat(
      Reads[SeqMap[String,A]] {
        case obj: JsObject =>
          obj.fields.foldLeft[JsResult[List[(String,A)]]](JsSuccess(Nil)) {
            case (accumulated,(key,value)) =>
              for {
                entries <- accumulated
                entry <- value.validate[A]
              } yield (key -> entry) :: entries
          }
            .map(entries => ListMap.from(entries.reverse))
        case _ => JsError("Expected object")
      },
      OWrites[SeqMap[String,A]](values =>
        JsObject(values.iterator
          .map {
            case (key,value) => key -> Json.toJson(value)
          }
          .toSeq)
      )
    )
}

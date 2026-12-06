package de.dnpm.dip.similarity.rd


import scala.util.Random
import de.dnpm.dip.rd.model.RDPatientRecord
import de.dnpm.dip.rd.gens.Generators._
import de.ekut.tbi.generators.Gen
import de.dnpm.dip.similarity.core._
import play.api.libs.json._


private[rd] object GeneratedRecords
{
  lazy val generatedRecords: Vector[RDPatientRecord] = {
    implicit val random: Random = new Random(108L)
    Vector
      .fill(TestSettings.generatedRecordCount)(Gen.of[RDPatientRecord].next)
      .zipWithIndex
      .map { case (record,i) =>
        // Retain generated codes and variants; a shared gene prevents matchmaking hard-filter losses.
        val raw = Json.toJsObject(record)
        val patient = (raw \ "patient").as[JsObject] ++ Json.obj("id" -> f"GEN-$i%03d")
        val diagnoses = (raw \ "diagnoses")
          .as[Vector[JsObject]]
          .map(d =>
            d ++
              Json.obj(
                "verificationStatus" ->
                  TestData.coding(
                    Vector("confirmed","provisional","partial","unconfirmed")(i % 4),
                    "dnpm-dip/rd/diagnosis/verification-status"
                  )
              )
          )
        val reports = (raw \ "ngsReports").as[Vector[JsObject]]
        val results = (reports.head \ "results").as[JsObject]
        // Recessive heterozygosity keeps the common feature from forcing every best-gene score to 1.0.
        val variants = (results \ "smallVariants").asOpt[Vector[JsValue]].getOrElse(Vector.empty) :+
          TestData.variant("SCN1A","c.1A>G",mode = Some("recessive"))
        val first = reports.head ++ Json.obj("results" -> (results ++ Json.obj("smallVariants" -> variants)))
        (
          raw ++
            Json.obj("patient" -> patient,"ngsReports" -> reports.updated(0,first),"diagnoses" -> diagnoses)
        ).as[RDPatientRecord]
      }
  }
}

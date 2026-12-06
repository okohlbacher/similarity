package de.dnpm.dip.similarity.itsupport


import java.util.Locale

import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.rd.model.RDPatientRecord
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import play.api.libs.json._


class GeneSetsTests
extends AnyFlatSpec
{

  private def coding(
    display: Option[String],
    code: String = ""
  ): JsObject =
    Json.obj(
      "code" -> (if (code.nonEmpty) code
                 else display.getOrElse("HGNC:1").trim.toUpperCase(Locale.ROOT)),
      "system" -> "https://www.genenames.org/"
    ) ++ display.fold(Json.obj())(d => Json.obj("display" -> d))


  private lazy val mtbReports = ToyTestData.generatedMtb.flatMap(r =>
    (Json.toJson(r) \ "ngsReports").asOpt[Vector[JsObject]].getOrElse(Vector.empty)
  )


  private def sample(
    key: String
  ): JsObject =
    mtbReports.flatMap(r => (r \ "results" \ key).asOpt[Vector[JsObject]].getOrElse(Vector.empty)).head


  private def mtb(
    results: JsObject
  ): MTBPatientRecord = {
    val base = Json.toJsObject(ToyTestData.generatedMtb.head)
    (base ++ Json.obj("ngsReports" -> Json.arr(mtbReports.head ++ Json.obj("results" -> results))))
      .as[MTBPatientRecord]
  }


  "GeneSets" must "gene symbols use trimmed upper-case display, then trimmed upper-case code, independently of locale" in {
    val original = Locale.getDefault
    try {
      Locale.setDefault(Locale.forLanguageTag("tr-TR"))
      Vector(Some(" kras ") -> "KRAS",Some("   ") -> "HGNC:I",None -> "HGNC:I").foreach {
        case (display,expected) =>
          val snv = sample("simpleVariants") ++ Json.obj("gene" -> coding(display," hgnc:i "))
          GeneSets.mtb(mtb(Json.obj("simpleVariants" -> Json.arr(snv)))) mustBe (Set(expected))
      }
    } finally Locale.setDefault(original)
  }


  "GeneSets" must "MTB includes every variant class, broad CNVs and both partners of DNA and RNA fusions across reports" in {
    val simple = sample("simpleVariants") ++ Json.obj(
      "gene"           -> coding(Some(" vus ")),
      "interpretation" -> Json.obj("code" -> "3","system" -> "https://www.ncbi.nlm.nih.gov/clinvar")
    )
    val cnv = sample("copyNumberVariants") ++ Json.obj(
      "reportedAffectedGenes" -> Vector("A","B","C","D").map(g => coding(Some(g)))
    )
    def fusion(
      key: String,
      a: String,
      b: String
    ): JsObject = {
      val value = sample(key)
      value ++ Json.obj(
        "fusionPartner5prime" -> ((value \ "fusionPartner5prime")
          .as[JsObject] ++ Json.obj("gene" -> coding(Some(a)))),
        "fusionPartner3prime" -> ((value \ "fusionPartner3prime").as[JsObject] ++ Json.obj(
          "gene" -> coding(Some(b))
        ))
      )
    }
    val record = mtb(
      Json.obj(
        "simpleVariants"     -> Json.arr(simple),
        "copyNumberVariants" -> Json.arr(cnv),
        "dnaFusions"         -> Json.arr(fusion("dnaFusions","DNA5","DNA3")),
        "rnaFusions"         -> Json.arr(fusion("rnaFusions","RNA5","RNA3"))
      )
    )
    val duplicate = record.copy(ngsReports = record.ngsReports.map(rs => rs.reverse ++ rs))
    GeneSets.mtb(duplicate) mustBe (Set("VUS","A","B","C","D","DNA5","DNA3","RNA5","RNA3"))
    new ToyGeneJaccard(GeneSets.mtb)
      .represent(duplicate)
      .toVector mustBe (Vector("A","B","C","D","DNA3","DNA5","RNA3","RNA5","VUS"))
    (GeneSets.mtb(record.copy(ngsReports = None)).isEmpty) mustBe true
  }


  "GeneSets" must "RD retains all variant genes including unscored and broad findings and removes duplicates" in {
    val raw     = Json.toJsObject(ToyTestData.generatedRd.head)
    val reports = (raw \ "ngsReports").as[Vector[JsObject]]
    val changed = reports.map { report =>
      val results = (report \ "results").as[JsObject]
      val fields  = results.fields.map {
        case (key,value) =>
          val updated = value
            .asOpt[Vector[JsObject]]
            .map(
              _.map(v =>
                v ++ Json.obj(
                  "genes" -> Json.arr(
                    coding(Some(" z ")),
                    coding(None," hgnc:1 "),
                    coding(Some("a")),
                    coding(Some("A")),
                    coding(Some("b")),
                    coding(Some("c"))
                  )
                )
              )
            )
          key -> updated.fold(value)(Json.toJson(_))
      }
      report ++ Json.obj("results" -> JsObject(fields))
    }
    val record = (raw ++ Json.obj("ngsReports" -> (changed.reverse ++ changed))).as[RDPatientRecord]
    GeneSets.rd(record) mustBe (Set("A","B","C","HGNC:1","Z"))
    new ToyOpaqueTopK(GeneSets.rd).represent(record).toVector mustBe (Vector("A","B","C","HGNC:1","Z"))
    (GeneSets.rd((raw ++ Json.obj("ngsReports" -> Json.arr())).as[RDPatientRecord]).isEmpty) mustBe true
  }

}

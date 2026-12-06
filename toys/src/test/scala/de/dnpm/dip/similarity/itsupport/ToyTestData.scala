package de.dnpm.dip.similarity.itsupport


import scala.util.Random

import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.rd.model.RDPatientRecord
import de.dnpm.dip.similarity.core._
import de.ekut.tbi.generators.Gen
import play.api.libs.json._


private[itsupport] object ToyTestData
{

  def withId[R: Reads: Writes](
    record: R,
    id: String
  ): R = {
    val json = Json.toJson(record).as[JsObject]
    (json ++ Json.obj("patient" -> ((json \ "patient").as[JsObject] ++ Json.obj("id" -> id)))).as[R]
  }


  lazy val generatedMtb: Vector[MTBPatientRecord] = {
    import de.dnpm.dip.mtb.gens.Generators._
    implicit val random: Random = new Random(1414L)
    Vector.tabulate(200)(i => withId(Gen.of[MTBPatientRecord].next,f"MTB-$i%03d"))
  }


  lazy val generatedRd: Vector[RDPatientRecord] = {
    import de.dnpm.dip.rd.gens.Generators._
    implicit val random: Random = new Random(1415L)
    Vector.tabulate(200)(i => withId(Gen.of[RDPatientRecord].next,f"RD-$i%03d"))
  }


  // Keep the DTO generator cohorts above intact for extraction tests. Rewrite
  // every gene-bearing variant field for engine/law tests, using a separate seed.
  private val genePool = Vector.tabulate(48)(i => f"TESTGENE$i%02d")


  private def diversify[R: Reads: Writes](
    records: Vector[R],
    seed: Long,
    genes: R => Set[String]
  ): Vector[R] = {
    val random = new Random(seed)
    records.zipWithIndex.map {
      case (record,i) =>
        val symbols = i match {
          case 0 | 1 => genePool.take(2)
          case 2     => Vector(genePool(0),genePool(2),genePool(3))
          case 4     => Vector(genePool(4))
          case n if n % 10 == 3 => Vector.empty
          case _ => random.shuffle(genePool).take(1 + random.nextInt(6))
        }
        var position = 0
        def coding(
          symbol: String
        ): JsObject =
          Json.obj("code" -> symbol,"display" -> symbol,"system" -> "https://www.genenames.org/")
        def rewrite(
          value: JsValue
        ): JsValue =
          value match {
            case obj: JsObject =>
              JsObject(obj.fields.map {
                // Mandatory single-gene fields cannot express an empty set. CNVs
                // and RD variants keep their findings with empty optional gene lists.
                case (key @ ("simpleVariants" | "dnaFusions" | "rnaFusions"),_) if symbols.isEmpty =>
                  key -> Json.arr()
                case ("gene",_) if symbols.nonEmpty =>
                  val symbol = symbols(position % symbols.size)
                  position += 1
                  "gene" -> coding(symbol)
                case (key @ ("genes" | "reportedAffectedGenes"),_) => key -> JsArray(symbols.map(coding))
                case (key,child)                                   => key -> rewrite(child)
              })
            case JsArray(values) => JsArray(values.map(rewrite))
            case other           => other
          }
        val rewritten = rewrite(Json.toJson(record)).as[R]
        require(genes(rewritten) == symbols.toSet,s"Incomplete gene rewrite for record $i")
        rewritten
    }
  }


  lazy val mtb: Vector[MTBPatientRecord] = diversify(generatedMtb,2414L,GeneSets.mtb)
  lazy val rd: Vector[RDPatientRecord]   = diversify(generatedRd,2415L,GeneSets.rd)


  lazy val mtbFixtures: Vector[MTBPatientRecord] = {
    // UUIDs and dates also come from outside the generator's seeded Random.
    // Freeze the generated DTO template for stable summaries, then apply the
    // same seeded gene rewrite as the engine cohort.
    val in = getClass.getResourceAsStream("/generated-template.json")
    val base =
      try Json.parse(in).as[MTBPatientRecord]
      finally in.close()
    diversify(Vector.tabulate(12)(i => withId(base,f"MTB-$i%03d")),2414L,GeneSets.mtb)
  }


  def service[R,E](
    adapter: UseCaseAdapter[R,E],
    metrics: Seq[SimilarityMetric[R]],
    records: IndexedSeq[R]
  ): SimilarityService[SimilarityEngine.Now] = {
    val engine = new SimilarityEngine(adapter,metrics,metrics.head.descriptor.id,Limits())
    bind(engine,records)
  }


  def bind[R,E](
    engine: SimilarityEngine[R,E],
    records: IndexedSeq[R]
  ): SimilarityService[SimilarityEngine.Now] = {
    val entries = records.map(engine.entry).sortBy(_.patientId)(Scoring.codePointOrdering)
    engine.bind(new CohortSource[EngineEntry[E]] {
      def snapshot: Option[(Long,IndexedSeq[EngineEntry[E]])] =
        Some(1L -> entries)
    })
  }


  def request(
    uc: String,
    id: String,
    metric: String
  ): SearchRequest =
    SearchRequest(
      Validation.Contract,
      UseCase.withName(uc),
      id,
      Some(metric),
      Some("STANDARD"),
      Map.empty,
      None,
      Some("NONE"),
      Some(200)
    )

}

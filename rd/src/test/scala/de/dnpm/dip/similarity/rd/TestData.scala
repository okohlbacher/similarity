package de.dnpm.dip.similarity.rd


import scala.util.Random
import de.dnpm.dip.rd.model.RDPatientRecord
import de.dnpm.dip.rd.gens.Generators._
import de.ekut.tbi.generators.Gen
import de.dnpm.dip.similarity.core._
import play.api.libs.json._
import scala.collection.immutable.SeqMap


private[rd] object TestData
{
  implicit val random: Random = new Random(732L)


  lazy val base: RDPatientRecord = Gen.of[RDPatientRecord].next


  def coding(code: String,system: String,display: String = ""): JsObject =
    Json.obj(
      "code" -> code,
      "system" -> system,
      "display" ->
        (if (display.isEmpty)
           code
         else
           display)
    )


  def variant(
    gene: String,
    allele: String,
    zygosity: String = "heterozygous",
    acmg: String = "4",
    mode: Option[String] = Some("dominant"),
    significance: String = "primary"
  ): JsObject = {
    val generated = Json.toJsObject(genSmallVariant(base.patient).next)
    generated ++
      Json.obj(
        "id" -> (gene + allele),
        "genes" -> Json.arr(coding("HGNC:1","https://www.genenames.org",gene)),
        "cDNAChange" -> allele,
        "proteinChange" -> "p.Arg1Gly",
        "zygosity" -> coding(zygosity,(generated \ "zygosity" \ "system").as[String]),
        "acmgClass" -> coding(acmg,"https://www.acmg.net"),
        "modeOfInheritance" -> mode.map(scoringMetric => coding(scoringMetric,"dnpm-dip/rd/variant/mode-of-inheritance")),
        "significance" -> coding(significance,"dnpm-dip/rd/variant/significance")
      )
  }


  def record(
    id: String,
    terms: IndexedSeq[String],
    status: String = "confirmed",
    code: Option[String] = Some("ORPHA:1"),
    variants: IndexedSeq[JsObject] = Vector.empty,
    band: String = "18-39",
    sex: String = "female"
  ): RDPatientRecord = {
    val recordJson = Json.toJsObject(base)
    val patient = (recordJson \ "patient").as[JsObject] ++
      Json.obj(
        "id" -> id,
        "birthDate" -> "2000-01",
        "gender" -> coding(sex,"http://hl7.org/fhir/administrative-gender")
      )
    val age = Map("0-1" -> 0,"1-5" -> 2,"6-12" -> 8,"13-17" -> 15,"18-39" -> 25,"40+" -> 45)(band)
    val dxCode: JsObject = code
      .map(c => coding(c,"https://www.orpha.net"))
      .getOrElse(coding("A00","http://fhir.de/CodeSystem/bfarm/icd-10-gm"))
    val diagnosis = (recordJson \ "diagnoses").as[Vector[JsObject]].head ++
      Json.obj(
        "onsetDate" -> f"${2000 + age}%04d-01",
        "verificationStatus" -> coding(status,"dnpm-dip/rd/diagnosis/verification-status"),
        "codes" -> Json.arr(dxCode)
      )
    val termBase = (recordJson \ "hpoTerms").as[Vector[JsObject]].head
    val report =
      Json.toJsObject(genNGSReport(base.patient).next) ++
        Json.obj("results" -> Json.obj("smallVariants" -> variants))
    (
      recordJson ++
        Json.obj(
          "patient" -> patient,
          "diagnoses" -> Json.arr(diagnosis),
          "hpoTerms" -> terms.map(t => termBase ++ Json.obj("value" -> coding(t,"https://hpo.jax.org"))),
          "ngsReports" -> Json.arr(report)
        )
    ).as[RDPatientRecord]
  }


  val leaf: Vector[String] =
    (
      for {
        s <- 1 to 5
        scoringMetric <- 1 to 4
        l <- 1 to 3
      }
        yield s"T:S$s.M$scoringMetric.L$l"
    ).toVector


  lazy val hpo: HPOTable = {
    val root = HPOTerm("T:ROOT",Vector.empty,0,"Root")
    val systems = (1 to 5).map(s => HPOTerm(s"T:S$s",Vector(root.id),1,s"System $s"))
    val mids =
      for {
        s <- 1 to 5
        scoringMetric <- 1 to 4
      }
        yield HPOTerm(s"T:S$s.M$scoringMetric",Vector(s"T:S$s"),2,s"Mid $s.$scoringMetric")
    val leaves =
      for {
        s <- 1 to 5
        scoringMetric <- 1 to 4
        l <- 1 to 3
      }
        yield HPOTerm(
          s"T:S$s.M$scoringMetric.L$l",
          Vector(s"T:S$s.M$scoringMetric"),
          3 + 0.25 * (l - 1).toDouble,
          s"Fixture term S$s.M$scoringMetric.L$l"
        )
    val all =
      Vector(root) ++ systems ++ mids ++ leaves :+ HPOTerm("T:XP",Vector("T:S1.M1","T:S2.M1"),4,"Multi-parent")
    HPOTable("2026-09-01",all.map(t => t.id -> t).toMap)
  }


  lazy val resources: RDResources = RDResources(hpo,SeqMap("hpo" -> hpo.version))


  lazy val metric = new DipRDV0(resources)


  lazy val adapter = new RDAdapter


  lazy val records: Vector[RDPatientRecord] = {
    val background = (0 until 20).map(k =>
      record(
        f"RD-B$k%02d",
        Vector(leaf(7 * k % 60),leaf((7 * k + 23) % 60),leaf((7 * k + 41) % 60)),
        code = Some(f"ORPHA:9$k%02d"),
        sex =
          if (k % 2 == 0)
            "male"
          else
            "female"
      )
    )
    def ts(ids: String*): Vector[String] =
      ids.toVector.map("T:" + _)
    val firstQueryTerms = ts("S1.M1.L1","S1.M2.L1","S2.M1.L1")
    val secondQueryTerms = ts("S3.M1.L1","S3.M3.L2","S4.M2.L3","S5.M4.L1")
    val thirdQueryTerms = ts("S1.M2.L2","S2.M3.L1","S3.M2.L1","S4.M3.L2")
    background.toVector ++
      Vector(
        record(
          "RD-Q1",
          firstQueryTerms :+ "T:S9.M9.L9",
          "unconfirmed",
          None,
          Vector(variant("SCN1A","c.1A>G",acmg = "3",mode = None)),
          "1-5"
        ),
        record(
          "RD-P1",
          firstQueryTerms :+ "T:S1",
          code = Some("ORPHA:33069"),
          variants = Vector(variant("SCN1A","c.1A>G",acmg = "5")),
          band = "1-5"
        ),
        record(
          "RD-P2",
          ts("S1.M1.L2","S1.M2.L3"),
          code = Some("ORPHA:33069"),
          variants = Vector(variant("SCN1A","c.2T>C")),
          band = "6-12",
          sex = "male"
        ),
        record("RD-P3",ts("S4.M1.L1","S5.M2.L2"),code = Some("ORPHA:999")),
        record(
          "RD-P4",
          ts("XP","S1.M2.L1"),
          "unconfirmed",
          None,
          Vector(variant("SCN1A","c.3G>A",acmg = "3",mode = None)),
          "1-5",
          "male"
        ),
        record(
          "RD-Q2",
          secondQueryTerms,
          "unconfirmed",
          None,
          Vector(variant("GENEA","c.100C>T",mode = Some("recessive"))),
          "0-1",
          "male"
        ),
        record(
          "RD-P5",
          secondQueryTerms.updated(3,"T:S5.M4.L2"),
          code = Some("ORPHA:1234"),
          variants = Vector(variant("GENEA","c.100C>T","homozygous","5",Some("recessive"))),
          band = "0-1"
        ),
        record(
          "RD-P6",
          secondQueryTerms.updated(1,"T:S3.M3.L1"),
          "provisional",
          Some("ORPHA:1234"),
          Vector(
            variant("GENEA","c.200G>A",mode = Some("recessive")),
            variant("GENEA","c.300del",mode = Some("recessive"))
          ),
          "1-5",
          "male"
        ),
        record("RD-Q3",thirdQueryTerms,"unconfirmed",None,Vector(variant("GENEB","c.50G>A")),"6-12"),
        record(
          "RD-P7",
          thirdQueryTerms,
          code = Some("ORPHA:777"),
          variants = Vector(variant("GENEB","c.50G>A",acmg = "5")),
          band = "6-12",
          sex = "male"
        )
      )
  }


  def cohort(patientRecords: IndexedSeq[RDPatientRecord] = records): Cohort[RDRepr] = {
    val sorted = patientRecords.sortBy(adapter.patientId)(Scoring.codePointOrdering)
    Cohort(1L,sorted.map(adapter.patientId),sorted.map(metric.represent))
  }


  def request(
    preset: String,
    queryId: String,
    overrides: Map[String,JsValue] = Map.empty,
    states: Map[String,FeatureState.Value] = Map.empty
  ): MetricRequest = {
    val params = Validation.complete(metric.descriptor,adapter.filters,Some(preset),overrides)
    MetricRequest(
      params,
      states,
      200,
      "NONE",
      id =>
        id != queryId &&
          adapter.admits(
            adapter.entry(records.find(adapter.patientId(_) == id).get),
            adapter.entry(records.find(adapter.patientId(_) == queryId).get),
            params
          )
    )
  }


  def service(
    patientRecords: IndexedSeq[RDPatientRecord] = records,
    scoringMetric: DipRDV0 = metric
  ): SimilarityService[SimilarityEngine.Now] = {
    val engine = new SimilarityEngine(adapter,Seq(scoringMetric),scoringMetric.descriptor.id,Limits())
    val entries = patientRecords.map(engine.entry).sortBy(_.patientId)(Scoring.codePointOrdering)
    engine.bind(
      new CohortSource[EngineEntry[RDEntry]] {
        def snapshot: Option[(Long,IndexedSeq[EngineEntry[RDEntry]])] =
          Some(1L -> entries)
      }
    )
  }


  def search(
    queryId: String,
    preset: String,
    overrides: Map[String,JsValue] = Map.empty,
    states: Option[Map[String,FeatureState.Value]] = None
  ): SearchRequest =
    SearchRequest(
    Validation.Contract,
    UseCase.RD,
    queryId,
    None,
    Some(preset),
    overrides,
    states,
    Some("NONE"),
    Some(200)
  )
}

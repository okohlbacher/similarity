package de.dnpm.dip.similarity.mtb


import org.scalatest.Assertion
import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._

class WorkedExamplesTests extends AnyFlatSpec
{
  import TestRecords._
  private val metric = new MTBSimilarityMetric(MTBResources.load())
  private def snv(
    gene: String,
    allele: String
  ) =
    ("SNV",gene,allele)
  private val query1 = build(
    "Q1",
    "C34.1",
    62,
    "female",
    Seq(snv("KRAS","G12C"),snv("TP53","R273H")),
    Map("tmb" -> "high","msi" -> "stable")
  )
  private val query2 = build(
    "Q2",
    "C43.5",
    55,
    "male",
    Seq(snv("BRAF","V600E"),("LOSS","CDKN2A","")),
    Map("tmb" -> "high","msi" -> "stable")
  )
  private val query3 = build(
    "Q3",
    "C25.0",
    45,
    "female",
    Seq(("FUSION","TPM3","NTRK1")),
    Map("tmb" -> "high","msi" -> "msi-high")
  )
  private val query4 = build(
    "Q4",
    "C50.4",
    52,
    "female",
    Seq(snv("PIK3CA","H1047R"),("AMP","ERBB2","")),
    Map("tmb" -> "low"),
    Seq("L01FD01","L01FD02","L01CD01")
  )
  private val query5 = build(
    "Q5",
    "C61",
    68,
    "male",
    Seq(snv("BRCA2","E1953*")),
    Map("hrd" -> "high"),
    Seq("L01XK01","L02BB04")
  )
  private val query6 = build(
    "Q6",
    "C34.1",
    66,
    "male",
    Seq(snv("EGFR","L858R"),snv("EGFR","T790M"),snv("TP53","R175H"))
  )
  private val query7 = build(
    "Q7",
    "C56",
    59,
    "female",
    Seq(snv("TP53","R213*"),snv("BRCA1","Q1756fs")),
    Map("hrd" -> "high")
  )
  private val candidate1 = build(
    "M1",
    "C34.3",
    58,
    "female",
    Seq(snv("KRAS","G12C"),snv("STK11","Q37*")),
    Map("tmb" -> "high","msi" -> "stable")
  )
  private val candidate2 = build(
    "M2",
    "C18.7",
    70,
    "male",
    Seq(snv("KRAS","G12D"),snv("PIK3CA","E545K")),
    Map("tmb" -> "low","msi" -> "stable")
  )
  private val candidate8 = build("M8","C34.2",80,"female",hasReport = false)
  private val candidate10 = build("M10","C50.9",40,"male",biomarkers = Map("tmb" -> "low"))
  private case class Example
  (
    number: Int,
    query: MTBPatientRecord,
    candidate: MTBPatientRecord,
    preset: String,
    scores: Vector[Option[Double]],
    s: Double,
    completeness: Double,
    label: String,
    overlap: Double
  )
  private val examples = Vector(
    Example(
      1,
      query1,
      candidate1,
      "GENE_PATHWAY",
      Vector(Some(.7),Some(.4),Some(1),None,Some(.92)),
      .668333,
      1,
      "HIGH",
      1
    ),
    Example(
      2,
      query1,
      candidate2,
      "GENE_PATHWAY",
      Vector(Some(0),Some(.123894),Some(.5),None,Some(.34)),
      .204956,
      1,
      "MEDIUM",
      .35
    ),
    Example(
      3,
      query2,
      build(
        "M3",
        "C43.6",
        49,
        "male",
        Seq(snv("BRAF","V600K"),("LOSS","CDKN2A,CDKN2B,MTAP","")),
        Map("tmb" -> "high")
      ),
      "MUTATION_EXACT",
      Vector(Some(.7),Some(.5),Some(1),None,Some(.88)),
      .648,
      1,
      "HIGH",
      1.6
    ),
    Example(
      4,
      query3,
      build(
        "M4",
        "C18.0",
        30,
        "male",
        Seq(("FUSION","LMNA","NTRK1")),
        Map("tmb" -> "high","msi" -> "mmr-deficient")
      ),
      "TUMOUR_AGNOSTIC",
      Vector(Some(.4),Some(1),Some(1),None,Some(.2)),
      .927273,
      1,
      "HIGH",
      1
    ),
    Example(
      5,
      query4,
      build(
        "M5",
        "C50.9",
        60,
        "female",
        Seq(snv("PIK3CA","E545K"),("AMP","ERBB2,GRB7","")),
        Map("tmb" -> "intermediate"),
        Seq("L01FD01","L01CD02","L01FD03","L02BG04")
      ),
      "THERAPY_COURSE",
      Vector(Some(.7),Some(.477876),Some(0),Some(.666667),Some(.84)),
      .592843,
      1,
      "HIGH",
      1.35
    ),
    Example(
      6,
      query5,
      build("M6","C61",71,"male",Seq(snv("ATM","R3008C")),Map("hrd" -> "high"),Seq("L02BX03","L01CD02")),
      "BALANCED",
      Vector(Some(1),Some(0),Some(1),Some(0),Some(.94)),
      .533846,
      1,
      "MEDIUM",
      0
    ),
    Example(
      7,
      query6,
      build(
        "M7",
        "C34.9",
        70,
        "male",
        Seq(
          snv("EGFR","E746_A750del"),
          snv("EGFR","C797S"),
          snv("TP53","R248Q"),
          ("AMP","MYC,PVT1,CASC8,CCAT1","")
        )
      ),
      "GENE_PATHWAY",
      Vector(Some(.7),Some(.337662),None,None,Some(.92)),
      .392359,
      .75,
      "HIGH",
      1.3
    ),
    Example(
      8,
      query1,
      candidate8,
      "GENE_PATHWAY",
      Vector(Some(.7),None,None,None,Some(.64)),
      .228333,
      .333333,
      "LOW",
      0
    ),
    Example(
      9,
      query7,
      build("M9","C56",63,"female",Seq(("LOSS","TP53",""),snv("BRCA1","E1836K")),Map("hrd" -> "low")),
      "MUTATION_EXACT",
      Vector(Some(1),Some(.222222),Some(0),None,Some(.92)),
      .503111,
      1,
      "HIGH",
      .6
    ),
    Example(
      10,
      query1,
      candidate10,
      "MUTATION_EXACT",
      Vector(Some(0),Some(0),Some(0),None,Some(.06)),
      .006,
      1,
      "NONE",
      0
    )
  )
  private def near(
    allele: Double,
    expected: Double
  ): Assertion =
    withClue(s"$allele != $expected") {
      (math.abs(allele - expected) <= 1e-6) mustBe true
    }
  examples.foreach { example =>
    "MTB worked examples" must s"reproduce extraction, scores and labels for example ${example.number}" in {
      val query = metric.represent(example.query)
      val candidate = metric.represent(example.candidate)
      val cohort = Cohort(1L,Vector("Q","P"),Vector(query,candidate))
      val values = Validation.complete(metric.descriptor,Nil,Some(example.preset),Map.empty)
      val metricRequest = MetricRequest(values,Map.empty,200,"NONE",_ == "P")
      val row = metric.score(cohort,metric.prepare(cohort),query,metricRequest).toOption.get.candidates.head
      row
        .modalities
        .zip(example.scores)
        .foreach { case (allele,expected) =>
          allele.s.isDefined mustBe expected.isDefined
          expected.foreach(x => near(allele.s.get,x))
        }
      near((row.modalities(1).explanation.extra.get \ "O").as[Double],example.overlap)
      row.label mustBe example.label
      val result =
        service(Vector(example.query,example.candidate),metric)
          .search(request(example.query.patient.id.value,example.preset),"test")
          .toOption
          .get
      near(result.results.head.S,example.s)
      near(result.results.head.C.get,example.completeness)
      result.results.head.label mustBe example.label
      (result.counts.checked == 1 && result.counts.eligible.contains(1)) mustBe true
      result.counts.byLabel.get(example.label) mustBe 1
      (result.overview.get \ "hits").as[Int] mustBe
        (if (Set("HIGH","MEDIUM")(example.label))
           1
         else
           0)
    }
  }
  "MTB worked examples" must "apply the molecular must-have rung cap independently of weights" in {
    val s = service(Vector(query1,candidate1,candidate2),metric)
    val states = Map("mol:KRAS|SNV|G12C" -> FeatureState.MUST)
    val exact = s.search(request("Q1","MUTATION_EXACT",states = states),"test").toOption.get
    exact.results.map(_.patientId) mustBe Vector("M1")
    val pathway = s.search(request("Q1",states = states),"test").toOption.get
    pathway.results.map(_.patientId) mustBe Vector("M1","M2")
  }
  "MTB worked examples" must "count all labels and summarize hits beyond the returned cut" in {
    val s = service(Vector(query1,candidate1,candidate2,candidate8,candidate10),metric)
    val result = s.search(request("Q1").copy(minLabel = Some("LOW"),limit = Some(1)),"test").toOption.get
    result.results.map(_.patientId) mustBe Vector("M1")
    result.counts.byLabel.get mustBe Map("HIGH" -> 1,"MEDIUM" -> 1,"LOW" -> 1,"NONE" -> 1)
    (result.overview.get \ "hits").as[Int] mustBe 2
  }
}

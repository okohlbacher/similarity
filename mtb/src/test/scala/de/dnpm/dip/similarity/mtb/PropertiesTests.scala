package de.dnpm.dip.similarity.mtb


import java.util.Locale
import scala.util.Random
import de.dnpm.dip.model.Id
import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import play.api.libs.json._

class PropertiesTests extends AnyFlatSpec
{
  import TestRecords._
  private val metric = new MTBSimilarityMetric(MTBResources.load())
  private val empty = MTBRepr(None,Vector.empty,Vector.empty,Map.empty,Vector.empty,None,None,None,false)
  private def score(
    query: MTBRepr,
    candidate: MTBRepr,
    parameters: Map[String,JsValue] = Map.empty,
    states: Map[String,FeatureState.Value] = Map.empty
  ): Option[CandidateScore] = {
    val cohort = Cohort(1L,Vector("Q","P"),Vector(query,candidate))
    val metricRequest = MetricRequest(
      Validation.complete(metric.descriptor,Nil,Some("GENE_PATHWAY"),parameters),
      states,
      200,
      "NONE",
      _ == "P"
    )
    metric.score(cohort,metric.prepare(cohort),query,metricRequest).toOption.get.candidates.headOption
  }
  private def feature(
    gene: String,
    a: String,
    kind: MolecularKind.Value = MolecularKind.SNV
  ) =
    Extraction.feature(gene,kind,a,MTBResources.load(),Some(a))
  private val query = empty.copy(
    entity = Some(Coded("C34.1","Lunge")),
    molecular = Vector(feature("KRAS","G12C"),feature("TP53","R273H")),
    biomarkers = Map("tmb" -> "high"),
    drugs = Vector(Coded("L01FD01","Drug")),
    ageYears = Some(62),
    sex = Some("female"),
    ecog = Some(1),
    hasNgsReport = true
  )
  private def reason(
    candidateScore: CandidateScore
  ): String = {
    val explanation = candidateScore.explanation.get
    (explanation.matches.isEmpty && explanation.facts.isEmpty && explanation.extra.isEmpty) mustBe true
    (explanation.notes.size == 1 && explanation.notes.head.code == "LABEL_REASON") mustBe true
    (explanation.notes.head.inRow && explanation.notes.head.group.isEmpty &&
      explanation.notes.head.tone == NoteTone.INFO) mustBe true
    explanation.notes.head.text
  }
  "MTB scoring" must "choose the first fired label rule and its first qualifying molecular edge" in {
    reason(score(query,query).get) mustBe "Gleiche Variante KRAS G12C; Entität gleicher ICD-10-Code (C34.1)"
    reason(score(query,query.copy(entity = Some(Coded("C34.9","Lunge")))).get) mustBe
      "Gleiche Variante KRAS G12C; Entität gleicher Dreisteller (C34)"
    reason(score(query,query.copy(entity = None)).get) mustBe "Gleiche Variante KRAS G12C"
    val gene = query.copy(molecular = Vector(feature("KRAS","G12D")))
    reason(score(query,gene).get) mustBe "Gleiches Gen KRAS"
    val firstGroup = query.copy(molecular =
      Vector(feature("KRAS","G12C").copy(alleleGroup = Some("G12")),feature("TP53","R273H"))
    )
    val laterExact = query.copy(molecular =
      Vector(feature("KRAS","G12D").copy(alleleGroup = Some("G12")),feature("TP53","R273H"))
    )
    reason(score(firstGroup,laterExact).get) mustBe
      "Gleiche Allelgruppe KRAS G12; Entität gleicher ICD-10-Code (C34.1)"
    reason(score(firstGroup,laterExact,Map("molecular.maxRung" -> JsNumber(1))).get) mustBe
      "Gleiche Variante TP53 R273H; Entität gleicher ICD-10-Code (C34.1)"
    reason(score(query.copy(molecular = Vector.empty),query).get) mustBe
      "Gemeinsamer definierender Biomarker TMB hoch"
    reason(score(empty,empty).get) mustBe "Keine Regel erfüllt"
    reason(score(empty.copy(entity = query.entity),query).get) mustBe
      "Passende Entität: gleicher ICD-10-Code (C34.1)"
    reason(score(empty.copy(drugs = query.drugs),query).get) mustBe "Gemeinsame Therapie Drug (L01FD01)"
    (reason(score(empty.copy(ageYears = query.ageYears,sex = query.sex),query).get).startsWith(
      "Sehr ähnliche Klinik (Alter 62 / 62; Geschlecht"
    )) mustBe true
    val resistant = query.copy(
      molecular = Vector(feature("KRAS","G12C",MolecularKind.RESISTANCE)),
      biomarkers = Map.empty,
      entity = None,
      drugs = Vector.empty,
      ageYears = None,
      sex = None,
      ecog = None
    )
    reason(score(resistant,resistant).get) mustBe "Keine Regel erfüllt"
  }
  "MTB scoring" must "relax entity label rules only for ignored entities and tumour-agnostic profiles" in {
    def description(
      parameters: Map[String,JsValue],
      states: Map[String,FeatureState.Value]
    ) =
      metric.queryFeatures(
        query,
        MetricRequest(
          Validation.complete(metric.descriptor,Nil,Some("GENE_PATHWAY"),parameters),
          states,
          50,
          "NONE",
          _ => true
        )
      )
    val ignored = description(Map.empty,Map("ent" -> FeatureState.IGNORE))
    val agnostic = description(Map("tumourAgnostic" -> JsBoolean(true)),Map.empty)
    Vector(ignored,agnostic).foreach { d =>
      val warning = d.warnings.find(_.code == "LABEL_RULE_RELAXED").get
      (warning.text ==
        "Die Entität wird nicht berücksichtigt: „hoch“ setzt jetzt keine passende Entität voraus." &&
        warning.items.isEmpty) mustBe true
      (d.labelLegend
        .get
        .startsWith("●●● hoch: gleiche Variante, gleiche Allelgruppe oder gleiches Fusions-Treibergen (Entität wird nicht berücksichtigt).")) mustBe
        true
    }
    val zero = description(Map("weight.entity" -> JsNumber(0)),Map.empty)
    (!zero.warnings.exists(_.code == "LABEL_RULE_RELAXED")) mustBe true
    zero.labelLegend mustBe description(Map.empty,Map.empty).labelLegend
    val other = query.copy(entity = Some(Coded("C18.7","Colon")))
    score(query,other,Map("weight.entity" -> JsNumber(0))).get.label mustBe "MEDIUM"
    reason(score(query,other,states = Map("ent" -> FeatureState.IGNORE)).get) mustBe
      "Gleiche Variante KRAS G12C; Entität wird nicht berücksichtigt"
    val similarityService = service(
      Vector(
        build("RELAX-Q","C34.1",62,"female",Seq(("SNV","KRAS","G12C"))),
        build("RELAX-P","C18.7",62,"female",Seq(("SNV","KRAS","G12C")))
      ),
      metric
    )
    val relaxed =
      similarityService.search(request("RELAX-Q",states = Map("ent" -> FeatureState.IGNORE)),"test").toOption.get
    (relaxed.warnings.exists(_.code == "LABEL_RULE_RELAXED") && relaxed.labelLegend == ignored.labelLegend) mustBe
      true
    (relaxed.results.head.label == "HIGH" && relaxed.results.head.rowItems.get.notes.size == 1) mustBe true
    val displays = zero.features.map(f => f.id -> f.display).toMap
    (displays("bio:tmb") == "TMB Hoch" && displays("clin:age") == "62 Jahre") mustBe true
    Vector(
      "tmb" -> Vector("low" -> "Niedrig","intermediate" -> "Mittel","high" -> "Hoch"),
      "hrd" -> Vector("low" -> "Niedrig","intermediate" -> "Mittel","high" -> "Hoch"),
      "msi" -> Vector("stable" -> "Stabil","msi-low" -> "MSI-low","unstable" -> "Instabil")
    ).foreach { case (key,classes) =>
      classes.foreach { case (code,text) =>
        val metricRequest = MetricRequest(
          Validation.complete(metric.descriptor,Nil,Some("GENE_PATHWAY"),Map.empty),
          Map.empty,
          50,
          "NONE",
          _ => true
        )
        metric
          .queryFeatures(query.copy(biomarkers = Map(key -> code)),metricRequest)
          .features
          .find(_.id == "bio:" + key)
          .get
          .display mustBe
          (if (code == "msi-low")
             text
           else
             key.toUpperCase(Locale.ROOT) + " " + text)
      }
    }
  }
  "MTB scoring" must "raise completeness without changing similarity when missing data becomes zero" in {
    val values = Validation.complete(metric.descriptor,Nil,Some("GENE_PATHWAY"),Map.empty)
    val missing = score(query,empty).get
    val zero = score(query,empty.copy(entity = Some(Coded("C18.7","Colon")))).get
    val a = WeightedSum.aggregate(metric.descriptor,values,missing)
    val b = WeightedSum.aggregate(metric.descriptor,values,zero)
    (a.S == b.S && a.C.get < b.C.get) mustBe true
  }
  "MTB scoring" must "preserve dominance for seeded weight vectors and single modalities" in {
    val a = score(query,query).get
    val b = score(query,empty.copy(hasNgsReport = true,entity = Some(Coded("C18.7","Colon")))).get
    val random = new Random(2402L)
    (0 until TestSettings.weightVectorCount).foreach { _ =>
      val weights =
        metric.descriptor.modalities.map(m => s"weight.${m.id}" -> Json.toJson(random.nextInt(4))).toMap
      val values = Validation.complete(
        metric.descriptor,
        Nil,
        Some("GENE_PATHWAY"),
        weights.updated("weight.molecular",Json.toJson(3))
      )
      (WeightedSum.aggregate(metric.descriptor,values,a).S >=
        WeightedSum.aggregate(metric.descriptor,values,b).S) mustBe true
    }
  }
  "MTB scoring" must "apply every must-have condition and reject unknown feature ids" in {
    val same = score(query,query).get
    same.label mustBe "HIGH"
    val ids = metric
      .queryFeatures(
        query,
        MetricRequest(
          Validation.complete(
            metric.descriptor,
            Nil,
            Some("GENE_PATHWAY"),
            Map("clinical.ecog" -> JsBoolean(true))
          ),
          Map.empty,
          200,
          "NONE",
          _ => true
        )
      )
      .features
      .map(_.id)
    ids.foreach { id =>
      val states = Map(id -> FeatureState.MUST)
      (score(query,query,Map("clinical.ecog" -> JsBoolean(true)),states).nonEmpty) mustBe true
      withClue(id) {
        (score(query,empty,Map("clinical.ecog" -> JsBoolean(true)),states).isEmpty) mustBe true
      }
    }
    (score(query,empty,Map("biomarker.tmb" -> JsBoolean(false)),Map("bio:tmb" -> FeatureState.MUST))
      .nonEmpty) mustBe true
    (score(query,empty,Map.empty,Map("clin:ecog" -> FeatureState.MUST)).nonEmpty) mustBe true
    (score(query,empty,Map.empty,Map("missing" -> FeatureState.MUST)).nonEmpty) mustBe true
    val record = build("Q","C34.1",62,"female")
    val invalid = service(Vector(record),metric).search(
      request(
        "Q",
        states = Map(
          "1" -> FeatureState.MUST,
          "2" -> FeatureState.MUST,
          "3" -> FeatureState.MUST,
          "4" -> FeatureState.MUST
        )
      ),
      "test"
    )
    (invalid.left.toOption.exists(_.isInstanceOf[SimilarityError.Invalid])) mustBe true
  }
  "MTB scoring" must "remove ignored features from scoring and explanations" in {
    val candidate = query.copy(entity = Some(Coded("C18.7","Colon")))
    val id = query.molecular.head.id
    val ignored = score(query,candidate,states = Map(id -> FeatureState.IGNORE)).get
    val removed = score(query.copy(molecular = query.molecular.tail),candidate).get
    ignored mustBe removed
    val withoutBio = score(query,candidate,states = Map("bio:tmb" -> FeatureState.IGNORE)).get
    withoutBio.modalities.map(_.s) mustBe
      score(query.copy(biomarkers = Map.empty),candidate).get.modalities.map(_.s)
    score(query,candidate).get.label mustBe "MEDIUM"
    val entityIgnored = score(query,candidate,states = Map("ent" -> FeatureState.IGNORE)).get
    (entityIgnored.label == "HIGH" && entityIgnored.modalities.head.s.isEmpty) mustBe true
  }
  "MTB scoring" must "preserve molecular scores and must-have matches when relaxing the ladder" in {
    val candidates = Vector(
      query,
      query.copy(molecular = Vector(feature("KRAS","G12D"))),
      query.copy(molecular = Vector(feature("NRAS","G12D")))
    )
    candidates.foreach { candidate =>
      val rows = (1 to 4).map(cap => score(query,candidate,Map("molecular.maxRung" -> Json.toJson(cap))).get)
      (rows.map(_.modalities(1).s.get).sliding(2).forall(xs => xs.head <= xs.last)) mustBe true
      val must = (1 to 4).map(cap =>
        score(
          query,
          candidate,
          Map("molecular.maxRung" -> Json.toJson(cap)),
          Map(query.molecular.head.id -> FeatureState.MUST)
        ).nonEmpty
      )
      (must.sliding(2).forall(xs => !xs.head || xs.last)) mustBe true
    }
    val candidate = query.copy(entity = Some(Coded("C34.9","Lunge")))
    val scores = Vector("CODE","CATEGORY","BLOCK").map(gene =>
      score(query,candidate,Map("entity.granularity" -> JsString(gene))).get.modalities.head.s.get
    )
    scores mustBe Vector(0,.7,.7)
  }
  "MTB scoring" must "score resistance without label evidence and include the expert threshold" in {
    val resistance = feature("EGFR","T790M",MolecularKind.RESISTANCE)
    val onlyResistance = empty.copy(molecular = Vector(resistance),hasNgsReport = true)
    score(onlyResistance,onlyResistance).get.label mustBe "NONE"
    (score(onlyResistance,onlyResistance.copy(molecular = Vector(feature("EGFR","L858R"))))
      .get
      .modalities(1)
      .s
      .contains(0.0)) mustBe true
    val params = Validation.complete(
      metric.descriptor,
      Nil,
      Some("GENE_PATHWAY"),
      Map("allModalitiesMustMatch" -> JsBoolean(true))
    )
    def scores(
      v: Option[Double]
    ) =
      metric.descriptor.modalities.map(m => m.id -> v)
    (ExpertFilter.accepts(scores(Some(.3)),params)) mustBe true
    (!ExpertFilter.accepts(scores(Some(.2999999999)),params)) mustBe true
    (!ExpertFilter.accepts(scores(None),params)) mustBe true
    (score(query,empty,Map("allModalitiesMustMatch" -> JsBoolean(true))).isEmpty) mustBe true
  }
  "MTB scoring" must "use default feature states and suppress scores for disabled modalities" in {
    val query = build("Q","C34.1",40,"female",Seq(("SNV","KRAS","G12C")),Map("tmb" -> "high"))
    val copy = query.copy(patient = query.patient.copy(id = Id("P")))
    val service = TestRecords.service(Vector(query,copy),metric)
    metric
      .descriptor
      .presets
      .foreach { preset =>
        val parameters = Map(
          "biomarker.tmb" -> JsBoolean(false),
          "biomarker.msi" -> JsBoolean(false),
          "biomarker.hrd" -> JsBoolean(false),
          "clinical.age" -> JsBoolean(false),
          "clinical.sex" -> JsBoolean(false),
          "clinical.ecog" -> JsBoolean(false)
        )
        val result =
          service.search(request("Q",preset.id,parameters).copy(featureStates = None),"test").toOption.get
        (result.request.featureStates.isEmpty) mustBe true
        (!result.queryAssessable("biomarker") && !result.queryAssessable("clinical")) mustBe true
        (result
          .results
          .head
          .modalities
          .filter(m => Set("biomarker","clinical")(m.modality))
          .forall(_.s.isEmpty)) mustBe true
        (metric.defaultFeatureStates(metric.represent(query),preset.id).isEmpty) mustBe true
      }
  }
  "MTB scoring" must "match fresh searches when reranking seeded pools" in {
    val records =
      Vector.tabulate(20)(i =>
        build(
          f"P$i%02d",
          "C34.1",
          30 + i,
          "female",
          Seq(
            (
              "SNV",
              "KRAS",
              if (i % 2 == 0)
                "G12C"
              else
                "G12D"
            )
          ),
          Map("tmb" -> "high")
        )
      )
    val service = TestRecords.service(records,metric)
    val first = service.search(request("P00"),"test").toOption.get
    val random = new Random(2402L)
    (0 until 20).foreach { _ =>
      val weights = metric
        .descriptor
        .modalities
        .map(m => s"weight.${m.id}" -> Json.toJson(random.nextInt(4)))
        .toMap
        .updated("weight.molecular",Json.toJson(3))
      val fresh = service.search(request("P00",parameters = weights),"test").toOption.get
      fresh.counts.byLabel mustBe first.counts.byLabel
      (!fresh.results.exists(_.patientId == "P00") && !fresh.pool.get.entries.exists(_.patientId == "P00")) mustBe
        true
      (fresh.counts.checked == 19 && fresh.counts.byLabel.get.values.sum == 19) mustBe true
      val local = WeightedSum.rerank(metric.descriptor,first.pool.get.entries,fresh.request)
      Json.toJson(local) mustBe Json.toJson(fresh.results)
      (fresh
        .results
        .map(r => metric.descriptor.labels.find(_.id == r.label).get.rank)
        .sliding(2)
        .forall(xs => xs.head >= xs.last)) mustBe true
    }
  }

  "The COSMIC driver weight" must "count COSMIC-listed variants 1.2-fold in the molecular score only when enabled" in {
    val kras = feature("KRAS","G12C")
    val q = query.copy(cosmic = Set(kras.id))
    val c = query.copy(molecular = Vector(kras),cosmic = Set(kras.id))
    def molecular(parameters: Map[String,JsValue]) = {
      val result = score(q,c,parameters).get
      result -> result.modalities.find(_.modality == "molecular").get.s.get
    }
    val (off,offScore) = molecular(Map.empty)
    val (on,onScore) = molecular(Map("molecular.cosmicWeight" -> JsBoolean(true)))
    offScore mustBe 0.5 +- 1e-9
    onScore mustBe (1.2 / 2.2) +- 1e-9
    on.label mustBe off.label
    molecular(Map("molecular.cosmicWeight" -> JsBoolean(true),"measure" -> JsString("JACCARD")))._2 mustBe
      (1.2 / (2.2 + 1.2 - 1.2)) +- 1e-9
  }
}

package de.dnpm.dip.similarity.core


import scala.collection.immutable.SeqMap
import JsonSupport._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._
import TestKit._


class JsonTests extends AnyFlatSpec with Matchers
{
  private def read(
    name: String
  ): JsValue = {
    val in = getClass.getResourceAsStream(s"/contract-examples/$name")
    try Json.parse(in)
    finally in.close()
  }
  private def roundtrip(
    json: JsValue
  ): JsValue =
    json match {
      case _
          if (json \ "metrics")
            .isDefined =>
        Json.toJson(json.as[SimilarityConfig])
      case _
          if (json \ "defaultPreset")
            .isDefined =>
        Json.toJson(json.as[IndexPatientView])
      case _
          if (json \ "rerank")
            .isDefined =>
        Json.toJson(json.as[ExplanationRequest])
      case _
          if (json \ "row")
            .isDefined && (json \ "request")
            .isDefined =>
        Json.toJson(json.as[ExplanationResult])
      case _
          if (json \ "indexPatientId")
            .isDefined && (json \ "parameters")
            .isDefined =>
        Json.toJson(json.as[SearchRequest])
      case _ => Json.toJson(json.as[SearchResult])
    }
  private def members(
    json: JsValue
  ): Vector[Vector[String]] =
    json match {
      case o: JsObject =>
        Vector(o.fields.map(_._1)
          .toVector) ++ o.fields.toVector
          .flatMap(x => members(x._2))
      case JsArray(xs) =>
        xs.toVector
          .flatMap(members)
      case _ => Vector.empty
    }
  "Json" must "preserve public map order through constructors and JSON" in {
    val keys = Vector("z","b","q","a","x","d","c")
    val values = SeqMap.from(keys.map(_ -> JsNumber(1)))
    val resources = SeqMap.from(keys.map(_ -> "1"))
    val states = SeqMap.from(keys.map(_ -> FeatureState.MUST))
    val flags = SeqMap.from(keys.map(_ -> true))
    val counts = SeqMap.from(keys.map(_ -> 1))
    def ordered[A: Format](
      m: SeqMap[String,A]
    ): Unit = {
      val json = Json.toJsObject(m)
      json.fields.map(_._1) mustBe keys
      json.as[SeqMap[String,A]]
          .keys
          .toVector mustBe keys
      ()
    }
    ordered(values)
    ordered(resources)
    ordered(states)
    ordered(flags)
    ordered(counts)
    val d = descriptor("ordered",true)
      .copy(resources = resources,presets = Vector(Preset("p","P",SortMode.SCORE,values,false)))
    val profile = EffectiveProfile("ordered","p",values,states,"yes",1)
    val view = IndexPatientView(
      Validation.Contract,
      UseCase.MTB,
      "q",
      "ordered",
      resources,
      "p",
      profile,
      SeqMap.from(keys.map(_ -> states)),
      Vector.empty,
      flags,
      None,
      Vector.empty,
      Json.obj()
    )
    val result = SearchResult(
      Validation.Contract,
      UseCase.MTB,
      "q",
      "ordered",
      resources,
      profile,
      Vector.empty,
      flags,
      None,
      Counts(7,Some(7),0,Some(counts)),
      None,
      Some(Pool(Vector.empty,counts,None)),
      Vector.empty,
      Vector.empty
    )
    Seq(Json.toJson(d),Json.toJson(view),Json.toJson(result))
      .foreach { json =>
        val output =
          if (
            (json \ "id")
              .isDefined
          )
            Json.toJson(json.as[MetricDescriptor])
          else if (
            (json \ "patientId")
              .isDefined
          )
            Json.toJson(json.as[IndexPatientView])
          else
            Json.toJson(json.as[SearchResult])
        members(output) mustBe members(json)
      }
    (Json.toJson(d) \ "resources")
      .as[JsObject]
      .fields.map(_._1) mustBe keys
    (Json.toJson(d) \ "presets")(0)
      .as[JsObject]
      .value("values")
      .as[JsObject]
      .fields.map(_._1) mustBe keys
    (view.resources.keys
      .toVector == keys && result.resources.keys
      .toVector == keys) mustBe true
    (profile.parameters.keys
      .toVector == keys && profile.featureStates.keys
      .toVector == keys) mustBe true
    (view.presetFeatureStates.keys
      .toVector == keys &&
      view.presetFeatureStates.values
        .forall(_.keys
          .toVector == keys)) mustBe true
    (view.queryAssessable.keys
      .toVector == keys && result.queryAssessable.keys
      .toVector == keys) mustBe true
    (result.counts.byLabel.get
      .keys
      .toVector == keys &&
      result.pool.get
        .outsideByLabel.keys
        .toVector == keys) mustBe true
  }
  "Json" must "round trip contract examples with explicit nulls and member order" in {
    val names =
      for (
        uc <- Vector("mtb","rd");
        kind <- Vector(
          "config",
          "index-patient",
          "search-request",
          "search-result",
          "explanation-request",
          "explanation-result"
        )
      )
        yield s"$uc-$kind.json"
    val examples = names :+ "mtb-search-result-toy.json"
    examples.size mustBe 13
    examples.foreach { name =>
      val input = read(name)
      val output = roundtrip(input)
      withClue(name) { (output == input) mustBe true }
      withClue(name) { (members(output) == members(input)) mustBe true }
    }
  }
  "Json" must "retain serialized explanation request examples" in {
    for (useCase <- Vector("mtb","rd")) {
      val input = read(s"$useCase-explanation-request.json")
      val request =
        Validation.readExplanationRequest(input)
          .toOption
          .get
      Json.stringify(Json.toJson(request)) mustBe Json.stringify(input)
      request.search mustBe input.as[SearchRequest]
    }
  }
  "Json" must "preserve public member order in generic summaries and overviews" in {
    for (m <- Seq(new Total,new TopK)) {
      val e = engine(m)
      val service = e.bind(new Source(e))
      val req = request(m.descriptor.id)
      val result =
        service.search(req,"fixtures")
          .toOption
          .get
      val summaries =
        result.results.map(_.summary) ++ result.pool.toVector
          .flatMap(_.entries.map(_.summary))
      val summaryMembers = Vector(
        "ageYears",
        "ageBand",
        "sex",
        "vitalStatus",
        "managingSite",
        "mainDiagnosis",
        "diagnoses",
        "verificationStatus",
        "lastRecommendation",
        "bestResponse",
        "genes"
      )
      (summaries.nonEmpty) mustBe true
      summaries.foreach(s => s.fields.map(_._1) mustBe summaryMembers)
      result.overview.foreach(o =>
        o.fields.map(_._1) mustBe Vector(
          "hits",
          "withRecommendation",
          "therapyStarted",
          "evaluable",
          "responders",
          "bestResponse",
          "byVerificationStatus",
          "topDiagnoses",
          "topGenes"
        )
      )
    }
  }
  "Json" must "reject unknown enum values and permit free strings and extra objects" in {
    val d = descriptor("unseen",true)
    Json.toJson(d.copy(aggregation = d.aggregation.copy(kind = "unseen")))
      .as[MetricDescriptor]
      .aggregation
      .kind mustBe "unseen"
    val json = Json.toJsObject(d)
    val bad = json + ("modalityScale" -> Json.obj("kind" -> "unseen","text" -> JsNull))
    (bad.validate[MetricDescriptor]
      .isError) mustBe true
    val r = Json.toJsObject(request()) + ("useCase" -> JsString("OTHER"))
    (r.validate[SearchRequest]
      .isError) mustBe true
    Json.toJson(request()
      .copy(contract = "free"))
      .as[SearchRequest]
      .contract mustBe "free"
    val explanation = Explanation(
      Vector.empty,
      Vector.empty,
      Vector.empty,
      Some(Json.obj("future" -> Json.arr(1,"x")))
    )
    Json.toJson(explanation)
      .as[Explanation] mustBe explanation
    ((Json.toJson(explanation)
      .as[JsObject] + ("extra" -> JsString("bad")))
      .validate[Explanation]
      .isError) mustBe true
    (Json.obj("code" -> "unknown","text" -> "Text","items" -> Json.arr())
      .validate[Warning]
      .isSuccess) mustBe true
  }
  "Json" must "omit absent request fields, distinguish empty states and ignore unknown members" in {
    val r = request()
      .copy(metric = None,preset = None,featureStates = None)
    val json = Json.toJsObject(r)
    (!json.keys("metric") && !json.keys("preset") && !json.keys("featureStates")) mustBe true
    (json.as[SearchRequest]
      .featureStates.isEmpty) mustBe true
    ((json + ("featureStates" -> Json.obj()))
      .as[SearchRequest]
      .featureStates.contains(Map.empty)) mustBe true
    val unknown = json + ("future" -> JsBoolean(true))
    unknown.as[SearchRequest] mustBe r
    (Json.toJson(unknown.as[SearchRequest]) != unknown) mustBe true
    ((json - "parameters")
      .validate[SearchRequest]
      .isError) mustBe true
    ((json + ("featureStates" -> Json.obj("x" -> "BAD")))
      .validate[SearchRequest]
      .isError) mustBe true
  }
  "Json" must "project row display fields in array order" in {
    val query = FeatureRef(Some("secret-query-id"),"Query",Some("secret-code"),Some("secret-detail"))
    val candidate = query.copy(id = Some("secret-candidate-id"),display = "Candidate")
    val relation = Relation("secret-relation","Related",RelationTone.NONE,Some(3))
    val matches = Vector(
      Match(Some(query),Some(candidate),Some(relation),Some(0.7),true,Some("secret-group")),
      Match(None,Some(candidate),None,None,true,None),
      Match(None,None,None,None,true,None),
      Match(Some(query),None,None,None,false,None)
    )
    val facts = Vector(
      Fact("secret-key","Fact",Some(Coded("secret","Q")),None,None,false,true,None),
      Fact("hidden","Hidden",None,None,None,true,false,None)
    )
    val notes = Vector(
      Note("secret-note","Visible",NoteTone.INFO,true,None),
      Note("hidden","Hidden",NoteTone.INFO,false,None)
    )
    val e = Explanation(matches,facts,notes,Some(Json.obj("secret-extra" -> 1)))
    val items = RowItems.of(e)
    items mustBe RowItems(
      Vector(
        RowMatch(Some("Candidate"),Some("Related (Index: Query)"),RelationTone.NONE),
        RowMatch(Some("Candidate"),None,RelationTone.NONE),
        RowMatch(None,None,RelationTone.NONE)
      ),
      Vector(RowFact("Fact",Some("Q"),None)),
      Vector(RowNote("Visible",NoteTone.INFO))
    )
    (!Json.stringify(Json.toJson(items))
      .contains("secret")) mustBe true
    val full = Row(
      "candidate",
      4,
      "label",
      0.7,
      Some(0.9),
      Some(e),
      Vector(ModalityResult("modality",9,Some(0.7),Some(0.7),true,Some(2),Some(3),Some(0.7),e)),
      Json.obj("summary" -> "complete")
    )
    val compact = CompactRow.of(full)
    (compact.rowItems.contains(items) && compact.modalities.head
      .rowItems == items &&
      compact.summary == full.summary) mustBe true
    (CompactRow.of(full.copy(explanation = None))
      .rowItems.isEmpty) mustBe true
    val json = Json.toJson(compact)
    (!Json.stringify(json)
      .contains("secret") && (json \ "modalities")(0)
      .as[JsObject]
      .keys ==
      Set("modality","s","g","assessable","step","w","contribution","rowItems")) mustBe true
  }
  "Json" must "retain nullable values in nested transport formats" in {
    val feature = QueryFeatureView("x",None,"X",None,FeatureState.ON,true,false,None)
    Json.toJson(feature)
      .as[QueryFeatureView] mustBe feature
    (Json.toJson(feature) \ "extra")
      .get mustBe JsNull
    val option = ParameterOption(JsNull,"Leer")
    Json.toJson(option)
      .as[ParameterOption] mustBe option
    val enabled = EnabledWhen("x",JsNull)
    Json.toJson(enabled)
      .as[EnabledWhen] mustBe enabled
  }
}

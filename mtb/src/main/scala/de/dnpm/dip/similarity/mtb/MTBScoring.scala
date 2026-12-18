package de.dnpm.dip.similarity.mtb


import de.dnpm.dip.mtb.model.{
  HRDScore,
  TMB
}
import de.dnpm.dip.similarity.core._
import play.api.libs.json._
import scala.collection.{
  Set,
  mutable
}
import MTBRules._

private[mtb] object ExpertFilter
{
  def accepts(
    scores: IndexedSeq[(String,Option[Double])],
    values: Map[String,JsValue]
  ): Boolean =
    !values("allModalitiesMustMatch").as[Boolean] ||
      scores.forall { case (modality,score) =>
        values(s"weight.$modality").as[Int] < minimumWeightStep || score.exists(_ >= allModalitiesThreshold)
      }
}

private[mtb] final case class MTBCore
(
  entityRung: Option[Int],
  entityScore: Option[Double],
  candidateFeatures: IndexedSeq[MolecularFeature],
  candidateDrugs: Map[String,IndexedSeq[Coded]],
  usedQuery: Set[Int],
  usedCandidate: Set[Int],
  overlap: Double,
  matching: IndexedSeq[MolecularMatch],
  molecularScore: Option[Double],
  bestRung: Option[Int],
  biomarkerParts: IndexedSeq[BiomarkerPart],
  biomarkerScore: Option[Double],
  definingShared: IndexedSeq[BiomarkerKey.Value],
  sharedDrugs: IndexedSeq[String],
  therapyScore: Option[Double],
  clinicalParts: IndexedSeq[ClinicalPart],
  clinicalScore: Option[Double],
  label: String
)
{
  def subScores: IndexedSeq[Option[Double]] =
    Vector(
      entityScore,
      molecularScore,
      biomarkerScore,
      therapyScore,
      clinicalScore
    )
}

private[mtb] final case class MolecularEdge
(
  rung: Int,
  queryIndex: Int,
  candidateIndex: Int
)

private[mtb] object MTBScoring
{
  private implicit val stringOrdering: Ordering[String] = Scoring.codePointOrdering
  val legend = MTBTexts.legend
  /** PM4Onco driver multiplier for a COSMIC-listed variant. */
  val CosmicWeight = 1.2
  private val relaxedLegend = MTBTexts.relaxedLegend
  private val modalities = Vector("entity","molecular","biomarker","therapy","clinical")
  private val bioKeys = BiomarkerKey.values.toVector.map(_.toString)
  private val clinKeys = ClinicalKey.values.toVector.map(_.toString)
  private def active(
    id: String,
    request: MetricRequest
  ): Boolean =
    !request.featureStates.get(id).contains(FeatureState.IGNORE) &&
      (if (id.startsWith("bio:"))
         request.parameters("biomarker." + id.drop(4)).as[Boolean]
       else if (id.startsWith("clin:"))
         request.parameters("clinical." + id.drop(5)).as[Boolean]
       else
         true)
  // Scoring specification 1.3: MSI classes combine several recorded model codes into one derived value.
  private val msiDisplays = MTBTexts.msiDisplays
  private[mtb] def msi(
    value: String
  ): Coded =
    Coded(value,msiDisplays(value))
  private val interpretationDisplays = Map(
    "tmb" ->
      TMB
        .Interpretation
        .display
        .map { case (value,text) =>
          value.toString -> text
        },
    "hrd" ->
      HRDScore
        .Interpretation
        .display
        .map { case (value,text) =>
          value.toString -> text
        }
  )
  private[mtb] def biomarker(
    key: String,
    code: String,
    display: Option[String]
  ): Coded =
    if (key == "msi")
      msi(code)
    else
      Coded(
        code,
        display
          .map(_.trim)
          .filter(_.nonEmpty)
          .orElse(interpretationDisplays.get(key).flatMap(_.get(code)))
          .getOrElse(code)
      )
  private[mtb] def drugKey(
    code: String,
    granularity: TherapyGranularity.Value
  ): String =
    if (granularity == TherapyGranularity.EXACT)
      code
    else
      code.take(atc4Length)
  private[mtb] def clinical(
    query: MTBRepr,
    key: String
  ): Option[Coded] =
    key match {
      case "age" =>
        query.ageYears.map(value => Coded(math.floor(value).toInt.toString,math.floor(value).toInt.toString))
      case "sex" =>
        query.sex.map(value => Coded(value,query.sexDisplay.getOrElse(value)))
      case _ =>
        query.ecog.map(value => Coded(value.toString,query.ecogDisplay.getOrElse(value.toString)))
    }
  private def display(
    feature: MolecularFeature
  ): String =
    if (feature.kind == MolecularKind.FUSION)
      feature.allele
    else
      s"${feature.gene} ${feature.allele}"
  private[mtb] def ref(
    feature: MolecularFeature
  ): FeatureRef =
    FeatureRef(Some(feature.id),display(feature),None,Some(MolecularKind.display(feature.kind)))
  def features(
    query: MTBRepr,
    request: MetricRequest
  ): QueryDescription = {
    def feature(
      id: String,
      modality: String,
      display: String,
      group: Option[String] = None,
      extra: Option[JsObject] = None
    ) =
      QueryFeature(id,Some(modality),display,group,active(id,request),true,extra)
    val features =
      query.entity.toVector.map(value => feature("ent","entity",value.display)) ++
        query
          .molecular
          .map(value =>
            feature(
              value.id,
              "molecular",
              MTBScoring.ref(value).display,
              Some(value.gene),
              Some(Json.toJsObject(MTBMolecularFeatureExtra(value.kind,value.allele,value.alleleGroup)))
            )
          ) ++
        bioKeys.flatMap(key =>
          query
            .biomarkerCodes
            .get(key)
            .map(value =>
              feature(
                "bio:" + key,
                "biomarker",
                if (key == "msi" && value.code == "msi-low")
                  value.display
                else
                  BiomarkerKey.display(BiomarkerKey.withName(key)) + " " + value.display
              )
            )
        ) ++ query.drugs.map(value => feature("ther:" + value.code,"therapy",value.display)) ++
        clinKeys.flatMap(key =>
          query
            .clinicalCodes(key)
            .map(value =>
              feature(
                "clin:" + key,
                "clinical",
                value.display +
                  (if (key == "age")
                     MTBTexts.years
                   else
                     "")
              )
            )
        )
    val warnings =
      if (query.molecular.exists(value => active(value.id,request)))
        Nil
      else
        List(Warning("NO_SCORED_VARIANTS",MTBTexts.noScoredVariants,Nil))
    val relaxed = !active("ent",request) || request.parameters("tumourAgnostic").as[Boolean]
    val labelWarning = Option.when(relaxed)(Warning("LABEL_RULE_RELAXED",MTBTexts.relaxedWarning,Nil)).toList
    QueryDescription(
      features,
      warnings ++ labelWarning,
      Some(
        if (relaxed)
          relaxedLegend
        else
          legend
      )
    )
  }
  // Scoring specification 3.2.3: resistance only to resistance (1/3); variant/fusion, allele group, gene/kind, pathway.
  def rung(
    queryValue: MolecularFeature,
    candidateValue: MolecularFeature,
    resources: MTBResources
  ): Option[Int] = {
    if (queryValue.kind == MolecularKind.RESISTANCE || candidateValue.kind == MolecularKind.RESISTANCE)
      Option.when(queryValue.kind == candidateValue.kind && queryValue.gene == candidateValue.gene)(
        if (queryValue.allele == candidateValue.allele)
          1
        else
          3
      )
    else if (
      queryValue.gene == candidateValue.gene && queryValue.kind == candidateValue.kind &&
      (queryValue.kind == MolecularKind.FUSION || queryValue.allele == candidateValue.allele)
    )
      Some(variantRung)
    else if (
      queryValue.gene == candidateValue.gene && queryValue.alleleGroup.nonEmpty &&
      queryValue.alleleGroup == candidateValue.alleleGroup
    )
      Some(alleleGroupRung)
    else if (queryValue.gene == candidateValue.gene && queryValue.kind == candidateValue.kind)
      Some(geneRung)
    else
      Option.when(
        resources
          .roleTable
          .pathways
          .values
          .exists(genes => genes.contains(queryValue.gene) && genes.contains(candidateValue.gene))
      )(pathwayRung)
  }
  private def compareEntities(
    query: MTBRepr,
    candidate: MTBRepr,
    resources: MTBResources
  ): Option[Int] =
    for {
      queryValue <- query.entity
      candidateValue <- candidate.entity
      rung <-
        if (queryValue.code == candidateValue.code)
          Some(sameCodeRung)
        else if (queryValue.code.take(categoryLength) == candidateValue.code.take(categoryLength))
          Some(sameCategoryRung)
        else
          Option.when(
            resources
              .blocks
              .exists(value =>
                value.from <= queryValue.code.take(categoryLength) &&
                  queryValue.code.take(categoryLength) <= value.to &&
                  value.from <= candidateValue.code.take(categoryLength) &&
                  candidateValue.code.take(categoryLength) <= value.to
              )
          )(sameBlockRung)
    } yield rung
  private def note(
    code: String,
    text: String
  ): Note =
    Note(code,text,NoteTone.INFO,false,None)
  private def mean(
    values: Seq[Double]
  ): Option[Double] =
    Option.when(values.nonEmpty)(values.sum / values.size.toDouble)
  private def drugText(
    drug: Coded
  ): String =
    s"${drug.display} (${drug.code})"
  def atc4Ref(
    code: String,
    drugs: IndexedSeq[Coded]
  ): FeatureRef =
    FeatureRef(None,code,Some(code),Some(drugs.sortBy(_.code).map(drugText).mkString("; ")))
  private final class MTBQuery
  (
    resources: MTBResources,
    query: MTBRepr,
    request: MetricRequest
  )
  {
    val queryDescription = features(query,request)
    val molecularCap = request.parameters("molecular.maxRung").as[Int]
    val entityCap = entityCaps(request.parameters("entity.granularity").as[String])
    val granularity = TherapyGranularity.withName(request.parameters("therapy.granularity").as[String])
    val measure = Measure.of(request.parameters)
    // PM4Onco driver weight (1 + λ, λ = 0.2 for COSMIC); off unless requested, so standard scores stay as specified.
    val cosmicWeighted = request.parameters.get("molecular.cosmicWeight").flatMap(_.asOpt[Boolean]).contains(true)
    def driver(patient: MTBRepr,feature: MolecularFeature): Double =
      if (cosmicWeighted && patient.cosmic(feature.id)) CosmicWeight else 1.0
    val queryFeatures = query
      .molecular
      .filter(value => active(value.id,request))
      .sortBy(value => (value.gene,value.kind.toString,value.allele))
    val queryDrugs = query
      .drugs
      .filter(value => active("ther:" + value.code,request))
      .groupBy(value => drugKey(value.code,granularity))
    val ignoredEntity = !active("ent",request)
    val mustFeatures = queryDescription
      .features
      .filter(value => value.active && request.featureStates.get(value.id).contains(FeatureState.MUST))
    val queryMissing =
      modalities
        .map { modality =>
          val features = queryDescription.features.filter(_.modality.contains(modality))
          modality ->
            (if (features.isEmpty)
               Some(note("NO_QUERY_DATA",if (modality == "therapy") MTBTexts.noQueryTherapy else MTBTexts.noQueryData))
             else if (!features.exists(_.active))
               Some(note("ALL_IGNORED",MTBTexts.allIgnored))
             else
               None)
        }
        .toMap
    val exactDrugRefs = query.exactDrugRefs
    val queryTherapyRefs = queryDrugs.map { case (code,drugs) =>
      code ->
        (if (granularity == TherapyGranularity.EXACT)
           exactDrugRefs(code)
         else
           atc4Ref(code,drugs))
    }
    val queryEntityRef = query.entityRef
    val queryMolecularRefs = query.molecularRefs

    def core(
      candidate: MTBRepr
    ): Option[MTBCore] = {
      val entityRung = compareEntities(query,candidate,resources)
      val entityScore =
        if (ignoredEntity || query.entity.isEmpty || candidate.entity.isEmpty)
          None
        else
          Some(entityRung.filter(_ <= entityCap).map(value => entityScores(value)).getOrElse(differentScore))
      val candidateFeatures = candidate.molecular.sortBy(value => (value.gene,value.kind.toString,value.allele))
      // Scoring specification 3.2.4: canonical greedy edges sort by descending λ, then query/candidate index.
      val edges =
        (
          for {
            (queryValue,queryIndex) <- queryFeatures.zipWithIndex
            (candidateValue,candidateIndex) <- candidateFeatures.zipWithIndex
            pairRung <- rung(queryValue,candidateValue,resources)
            if pairRung <= molecularCap
          } yield MolecularEdge(rung = pairRung,queryIndex = queryIndex,candidateIndex = candidateIndex)
        ).sortBy(edge => (-lambda(edge.rung),edge.queryIndex,edge.candidateIndex))
      val candidateDrugs =
        if (granularity == TherapyGranularity.EXACT)
          candidate.exactDrugs
        else
          candidate.atc4Drugs
      val must = mustFeatures.forall { feature =>
        if (feature.id == "ent")
          entityRung.exists(_ <= entityCap)
        else if (feature.id.startsWith("mol:"))
          candidate.hasNgsReport &&
          queryFeatures
            .find(_.id == feature.id)
            .exists(queryValue =>
              candidateFeatures.exists(candidateValue =>
                rung(queryValue,candidateValue,resources).exists(_ <= molecularCap)
              )
            )
        else if (feature.id.startsWith("bio:"))
          query
            .biomarkers
            .get(feature.id.drop(4))
            .exists(v => candidate.biomarkers.get(feature.id.drop(4)).contains(v))
        else if (feature.id.startsWith("ther:"))
          candidateDrugs.contains(drugKey(feature.id.drop(5),granularity))
        else
          feature.id match {
            case "clin:age" =>
              query
                .ageYears
                .exists(queryValue =>
                  candidate
                    .ageYears
                    .exists(candidateValue => math.abs(queryValue - candidateValue) <= mustAgeYears)
                )
            case "clin:sex" =>
              query.sex.nonEmpty && query.sex == candidate.sex
            case _ =>
              query
                .ecog
                .exists(queryValue =>
                  candidate.ecog.exists(candidateValue => math.abs(queryValue - candidateValue) <= mustEcog)
                )
          }
      }
      if (!must)
        None
      else {
        val usedQuery = mutable.Set.empty[Int]
        val usedCandidate = mutable.Set.empty[Int]
        val selected = edges.collect {
          case edge if !usedQuery(edge.queryIndex) && !usedCandidate(edge.candidateIndex) =>
            usedQuery += edge.queryIndex
            usedCandidate += edge.candidateIndex
            MolecularMatch(
              queryFeatures(edge.queryIndex),
              candidateFeatures(edge.candidateIndex),
              edge.rung,
              lambda(edge.rung)
            )
        }
        def weight(side: MTBRepr,feature: MolecularFeature): Double = driver(side,feature)
        val pairWeight = selected.map(m => math.min(weight(query,m.queryFeature),weight(candidate,m.candidateFeature)))
        val overlap = selected.zip(pairWeight).map { case (m,w) => m.lambda * w }.sum
        val querySize = queryFeatures.map(weight(query,_)).sum
        val candidateSize = candidateFeatures.map(weight(candidate,_)).sum
        val matching = selected.sortBy(value =>
          (value.queryFeature.gene,value.queryFeature.kind.toString,value.queryFeature.allele)
        )
        // Scoring specification 3.2.5: Tversky O / (O + α(|FQ|−O) + β(|FP|−O)), α=1, β=0.5.
        val molecularScore =
          if (queryFeatures.isEmpty || !candidate.hasNgsReport)
            None
          else if (candidateFeatures.isEmpty)
            Some(0.0)
          else if (measure == Measure.CHAMFER) {
            // PM4Onco Chamfer: each feature's best graded match in the other profile, mean of both directions.
            def best(side: MolecularEdge => Int,weights: IndexedSeq[Double]): Double =
              edges.groupMapReduce(side)(edge => lambda(edge.rung))(math.max)
                .map { case (index,value) => weights(index) * value }.sum / weights.sum
            Some((best(_.queryIndex,queryFeatures.map(weight(query,_))) +
              best(_.candidateIndex,candidateFeatures.map(weight(candidate,_)))) / 2)
          }
          else
            Measure.overlap(
              measure,
              overlap,
              querySize,
              candidateSize,
              overlap /
                (overlap +
                  alpha *
                  (querySize - overlap) +
                  beta *
                  (candidateSize - overlap))
            )
        // Scoring specification 3.2.5: use all non-resistance edges so exact matching gives the same label.
        val bestRung =
          edges
            .filter(edge => queryFeatures(edge.queryIndex).kind != MolecularKind.RESISTANCE)
            .map(_.rung)
            .minOption
        val biomarkerParts = bioKeys.map { key =>
          val queryValue = query.biomarkerCodes.get(key)
          val candidateValue = candidate.biomarkerCodes.get(key)
          val used = active("bio:" + key,request) && queryValue.nonEmpty && candidateValue.nonEmpty
          BiomarkerPart(
            BiomarkerKey.withName(key),
            queryValue,
            candidateValue,
            if (used)
              Some(
                if (queryValue.map(_.code) == candidateValue.map(_.code))
                  equalScore
                else
                  differentScore
              )
            else
              None,
            used
          )
        }
        val biomarkerScore = mean(biomarkerParts.flatMap(_.score))
        val definingShared = biomarkerParts
          .filter(value =>
            value.score.contains(equalScore) &&
              value
                .query
                .exists(result =>
                  result.code ==
                    (if (value.key == BiomarkerKey.msi)
                       "unstable"
                     else
                       "high")
                )
          )
          .map(_.key)
        val sharedDrugs = queryDrugs.keySet.intersect(candidateDrugs.keySet).toVector.sorted
        val therapyScore =
          if (queryDrugs.isEmpty || candidateDrugs.isEmpty)
            None
          else
            Measure.overlap(
              measure,
              sharedDrugs.size.toDouble,
              queryDrugs.size.toDouble,
              candidateDrugs.size.toDouble,
              sharedDrugs.size.toDouble / (queryDrugs.keySet ++ candidateDrugs.keySet).size.toDouble
            )
        val clinicalParts = clinKeys.map { key =>
          val queryValue = query.clinicalCodes(key)
          val candidateValue = candidate.clinicalCodes(key)
          val value =
            if (!active("clin:" + key,request) || queryValue.isEmpty || candidateValue.isEmpty)
              None
            else
              key match {
                case "age" =>
                  Some(
                    math.max(
                      differentScore,
                      equalScore - math.abs(query.ageYears.get - candidate.ageYears.get) / ageScale
                    )
                  )
                case "sex" =>
                  Some(
                    if (query.sex == candidate.sex)
                      equalScore
                    else
                      differentScore
                  )
                case _ =>
                  Some(
                    math.max(
                      differentScore,
                      equalScore - math.abs(query.ecog.get - candidate.ecog.get).toDouble / ecogScale
                    )
                  )
              }
          ClinicalPart(ClinicalKey.withName(key),queryValue,candidateValue,value,value.nonEmpty)
        }
        val clinicalScore = mean(clinicalParts.flatMap(_.score))
        Some(
          MTBCore(
            entityRung = entityRung,
            entityScore = entityScore,
            candidateFeatures = candidateFeatures,
            candidateDrugs = candidateDrugs,
            usedQuery = usedQuery,
            usedCandidate = usedCandidate,
            overlap = overlap,
            matching = matching,
            molecularScore = molecularScore,
            bestRung = bestRung,
            biomarkerParts = biomarkerParts,
            biomarkerScore = biomarkerScore,
            definingShared = definingShared,
            sharedDrugs = sharedDrugs,
            therapyScore = therapyScore,
            clinicalParts = clinicalParts,
            clinicalScore = clinicalScore,
            label = LabelRules.label(
              bestRung,
              entityRung.exists(_ <= sameCategoryRung),
              request.parameters("tumourAgnostic").as[Boolean],
              ignoredEntity,
              definingShared.nonEmpty,
              therapyScore,
              clinicalScore,
              clinicalParts.count(_.used)
            )
          )
        ).filter(result => ExpertFilter.accepts(modalities.zip(result.subScores),request.parameters))
      }
    }
    def labelReason(
      result: MTBCore
    ): Explanation = {
      def entity: String =
        result.entityRung match {
          case Some(`sameCodeRung`) =>
            MTBTexts.sameCode(query.entity.get.code)
          case _ =>
            MTBTexts.sameCategory(query.entity.get.code.take(categoryLength))
        }
      // Find the first edge satisfying the fired rule, even if a later edge has a better rung.
      def molecular: String = {
        val maxRung = math.min(
          request.parameters("molecular.maxRung").as[Int],
          if (result.label == "HIGH")
            alleleGroupRung
          else if (result.label == "MEDIUM")
            geneRung
          else
            pathwayRung
        )
        val edge =
          (
            for {
              queryValue <- queryFeatures.iterator
              if queryValue.kind != MolecularKind.RESISTANCE
              candidateValue <- result.candidateFeatures.iterator
              pairRung <- rung(queryValue,candidateValue,resources)
              if pairRung <= maxRung
            } yield MolecularMatch(queryValue,candidateValue,pairRung,lambda(pairRung))
          ).next()
        edge.rung match {
          case `variantRung` if edge.queryFeature.kind == MolecularKind.FUSION =>
            MTBTexts.fusionDriver(
              edge.queryFeature.gene,
              display(edge.queryFeature),
              display(edge.candidateFeature)
            )
          case `variantRung` =>
            MTBTexts.sameVariant(display(edge.queryFeature))
          case `alleleGroupRung` =>
            MTBTexts.sameAlleleGroup(edge.queryFeature.gene,edge.queryFeature.alleleGroup.get)
          case `geneRung` =>
            MTBTexts.sameGene(edge.queryFeature.gene)
          case _ =>
            MTBTexts.samePathway(display(edge.queryFeature),display(edge.candidateFeature))
        }
      }
      val finding =
        result.label match {
          case "HIGH" =>
            molecular +
              (if (ignoredEntity || request.parameters("tumourAgnostic").as[Boolean])
                 MTBTexts.ignoredEntity
               else
                 MTBTexts.entityPrefix + entity)
          case "MEDIUM" if result.bestRung.exists(_ <= geneRung) =>
            molecular
          case "MEDIUM" =>
            MTBTexts.definingBiomarker + BiomarkerKey.definingDisplay(result.definingShared.head)
          case "LOW" if result.bestRung.contains(pathwayRung) =>
            molecular
          case "LOW" if !ignoredEntity && result.entityRung.exists(_ <= sameCategoryRung) =>
            MTBTexts.concordantEntity + entity
          case "LOW" if result.sharedDrugs.nonEmpty =>
            MTBTexts.sharedTherapy +
              queryDrugs(result.sharedDrugs.head).sortBy(_.code).map(drugText).mkString("; ")
          case "LOW" =>
            MTBTexts.similarClinical +
              result
                .clinicalParts
                .filter(_.used)
                .map(value =>
                  ClinicalKey.reasonDisplay(value.key) + " " + value.query.get.display + " / " +
                    value.candidate.get.display
                )
                .mkString("; ") + ")"
          case _ =>
            MTBTexts.noRule
        }
      val text = finding.head.toUpper.toString + finding.tail
      // Label reasons are informational; NoteTone describes message severity rather than label strength.
      Explanation(Vector.empty,Vector.empty,Vector(Note("LABEL_REASON",text,NoteTone.INFO,true,None)),None)
    }
    def explained(
      id: String,
      candidate: MTBRepr,
      result: MTBCore
    ): CandidateScore = {
      val candidateEntityRef = candidate.entityRef
      val candidateMolecularRefs = candidate.molecularRefs
      val candidateUnscoredRefs = candidate.unscoredRefs
      val molecularDetail = MTBMolecularDetail(
        Matching.greedy,
        result.overlap,
        queryFeatures.size,
        result.candidateFeatures.size,
        result.bestRung,
        result.matching,
        queryFeatures
          .zipWithIndex
          .collect {
            case (feature,index) if !result.usedQuery(index) =>
              feature
          },
        result
          .candidateFeatures
          .zipWithIndex
          .collect {
            case (feature,index) if !result.usedCandidate(index) =>
              feature
          },
        candidate.unscored
      )
      def items(
        keys: Seq[String]
      ) =
        keys
        .toIndexedSeq
        .map(key =>
          TherapyItem(
            key,
            queryDrugs.getOrElse(key,Vector.empty).sortBy(_.code),
            result.candidateDrugs.getOrElse(key,Vector.empty)
          )
        )
      val therapyDetail = MTBTherapyDetail(
        granularity,
        items(result.sharedDrugs),
        items((queryDrugs.keySet -- result.candidateDrugs.keySet).toVector.sorted),
        items((result.candidateDrugs.keySet -- queryDrugs.keySet).toVector.sorted)
      )
      def explanation(
        modality: String,
        score: Option[Double],
        extra: JsObject,
        matches: IndexedSeq[Match] = Vector.empty,
        facts: IndexedSeq[Fact] = Vector.empty,
        notes: IndexedSeq[Note] = Vector.empty
      ): ModalityScore = {
        val missing =
          if (score.nonEmpty)
            Vector.empty
          else
            Vector(
              queryMissing(modality).getOrElse(
                if (modality == "molecular" && !candidate.hasNgsReport)
                  note("NO_NGS_REPORT",MTBTexts.noCandidateReport)
                else
                  note("NO_CANDIDATE_DATA",MTBTexts.noCandidateData)
              )
            )
        ModalityScore(
          modality,
          score,
          score.nonEmpty,
          modalities.indexOf(modality),
          Explanation(matches,facts,missing ++ notes,Some(extra))
        )
      }
      val entityRelation =
        if (query.entity.isEmpty || candidate.entity.isEmpty)
          None
        else
          Some(
            Relation(
              result
                .entityRung
                .map(value => Vector("","SAME_CODE","SAME_CATEGORY","SAME_BLOCK")(value))
                .getOrElse("DIFFERENT_ENTITY"),
              result
                .entityRung
                .map(value =>
                  Vector("",MTBTexts.sameCodeRelation,MTBTexts.sameCategoryRelation,MTBTexts.sameBlockRelation)(
                    value
                  )
                )
                .getOrElse(MTBTexts.differentEntity),
              if (result.entityRung.exists(_ <= entityCap)) {
                if (result.entityRung.contains(sameCodeRung))
                  RelationTone.EXACT
                else
                  RelationTone.PARTIAL
              } else
                RelationTone.NONE,
              result.entityRung
            )
          )
      val entityNotes =
        Option
          .when(result.entityRung.exists(_ > entityCap))(note("RUNG_NOT_ACCEPTED",MTBTexts.rungNotAccepted))
          .toVector ++
          Option
            .when(result.entityRung.exists(_ <= sameCategoryRung))(
              note("ENTITY_CONCORDANT",MTBTexts.entityConcordant)
            )
            .toVector
      val entityMatches =
        if (query.entity.isEmpty && candidate.entity.isEmpty)
          Vector.empty
        else
          Vector(Match(queryEntityRef,candidateEntityRef,entityRelation,result.entityScore,false,None))
      def molecularMatch(
        value: MolecularMatch,
        score: Option[Double]
      ): Match = {
        val (code,text) =
          if (value.queryFeature.kind == MolecularKind.RESISTANCE) {
            if (value.rung == variantRung)
              ("SAME_RESISTANCE_VARIANT",MTBTexts.sameResistanceVariant)
            else
              ("SAME_RESISTANCE_GENE",MTBTexts.sameResistanceGene)
          } else if (value.rung == variantRung && value.queryFeature.kind == MolecularKind.FUSION)
            ("SAME_FUSION_DRIVER",MTBTexts.fusionDriverRelation)
          else
            Vector(
              "" -> "",
              "SAME_VARIANT" -> MTBTexts.sameVariantRelation,
              "SAME_ALLELE_GROUP" -> MTBTexts.sameAlleleGroupRelation,
              "SAME_GENE" -> MTBTexts.sameGeneRelation,
              "SAME_PATHWAY" -> MTBTexts.samePathwayRelation
            )(value.rung)
        val relationText =
          text +
            (if (score.isEmpty)
               MTBTexts.notScored
             else
               "")
        Match(
          Some(queryMolecularRefs(value.queryFeature)),
          Some(candidateMolecularRefs(value.candidateFeature)),
          Some(
            Relation(
              code,
              relationText,
              // "=" only for identical values (a fusion with the same driver but another partner is related, not equal)
              if (value.rung == variantRung && queryMolecularRefs(value.queryFeature).display == candidateMolecularRefs(value.candidateFeature).display)
                RelationTone.EXACT
              else
                RelationTone.PARTIAL,
              Some(value.rung)
            )
          ),
          score,
          true,
          None
        )
      }
      val molecularMatches =
        result.matching.map(value => molecularMatch(value,Some(value.lambda))) ++
          molecularDetail
            .unmatchedQuery
            .map { queryValue =>
              val partner =
                if (!request.featureStates.get(queryValue.id).contains(FeatureState.MUST))
                  None
                else
                  result
                    .candidateFeatures
                    .flatMap(candidateValue =>
                      rung(queryValue,candidateValue,resources)
                        .filter(_ <= molecularCap)
                        .map(pairRung => MolecularMatch(queryValue,candidateValue,pairRung,lambda(pairRung)))
                    )
                    .sortBy(_.rung)
                    .headOption
              partner
                .map(value => molecularMatch(value,None))
                .getOrElse(Match(Some(queryMolecularRefs(queryValue)),None,None,None,false,None))
            } ++
          molecularDetail
            .candidateOnly
            .map(value => Match(None,Some(candidateMolecularRefs(value)),None,None,false,None)) ++
          candidateUnscoredRefs.map(value =>
            Match(
              None,
              Some(value),
              Some(Relation("UNSCORED",MTBTexts.unscored,RelationTone.NONE,None)),
              None,
              false,
              None
            )
          )
      val candidateTherapyRefs =
        if (granularity == TherapyGranularity.EXACT)
          candidate.exactDrugRefs
        else
          candidate.atc4DrugRefs
      val therapyMatches = (therapyDetail.shared ++ therapyDetail.queryOnly ++ therapyDetail.candidateOnly).map {
        value =>
          Match(
            queryTherapyRefs.get(value.code),
            candidateTherapyRefs.get(value.code),
            Option.when(value.queryDrugs.nonEmpty && value.candidateDrugs.nonEmpty)(
              if (granularity == TherapyGranularity.EXACT)
                Relation("SAME_DRUG",MTBTexts.sameDrug,RelationTone.EXACT,None)
              else
                Relation("SAME_DRUG_CLASS",MTBTexts.sameDrugClass,RelationTone.PARTIAL,None)
            ),
            None,
            false,
            None
          )
      }
      val biomarkerNotes =
        if (result.definingShared.isEmpty)
          Vector.empty
        else
          Vector(
            note(
              "DEFINING_SHARED",
              MTBTexts.definingShared +
                result.definingShared.map(key => BiomarkerKey.definingDisplay(key)).mkString(", ") + "."
            )
          )
      // The derived writer preserves the typed detail field order.
      val scores = Vector(
        explanation(
          "entity",
          result.entityScore,
          Json.toJsObject(
            MTBEntityDetail(
              query.entity,
              candidate.entity,
              result.entityRung,
              result.entityRung.exists(_ <= entityCap),
              result.entityRung.exists(_ <= sameCategoryRung)
            )
          ),
          entityMatches,
          notes = entityNotes
        ),
        explanation("molecular",result.molecularScore,Json.toJsObject(molecularDetail),molecularMatches),
        explanation(
          "biomarker",
          result.biomarkerScore,
          Json.toJsObject(MTBBiomarkerDetail(result.biomarkerParts,result.definingShared)),
          facts = result
            .biomarkerParts
            .map(value =>
              Fact(
                value.key.toString,
                BiomarkerKey.display(value.key),
                value.query,
                value.candidate,
                value.score,
                value.used,
                // the row shows the biomarker values both patients have
                value.query.nonEmpty && value.candidate.nonEmpty,
                None
              )
            ),
          notes = biomarkerNotes
        ),
        explanation("therapy",result.therapyScore,Json.toJsObject(therapyDetail),therapyMatches),
        explanation(
          "clinical",
          result.clinicalScore,
          Json.toJsObject(MTBClinicalDetail(result.clinicalParts)),
          facts = result
            .clinicalParts
            .map(value =>
              Fact(
                value.key.toString,
                ClinicalKey.display(value.key),
                value.query,
                value.candidate,
                value.score,
                value.used,
                false,
                None
              )
            )
        )
      )
      CandidateScore(id,result.label,scores,None,Some(labelReason(result)))
    }
  }

  def score(
    resources: MTBResources,
    cohort: Cohort[MTBRepr],
    query: MTBRepr,
    request: MetricRequest
  ): MetricResult = {
    val preparedQuery = new MTBQuery(resources,query,request)
    val candidates = cohort
      .ids
      .zip(cohort.members)
      .filter { case (id,_) =>
        request.eligible(id)
      }
      .flatMap { case (id,candidate) =>
        preparedQuery.core(candidate).map(result => preparedQuery.explained(id,candidate,result))
      }
    MetricResult(candidates,Nil)
  }
  private def explainPositions(
    cohort: Cohort[MTBRepr],
    preparedQuery: MTBQuery,
    request: MetricRequest,
    positions: IndexedSeq[Int]
  ): IndexedSeq[CandidateScore] =
    positions.map { position =>
      if (position < 0 || position >= cohort.ids.size || !request.eligible(cohort.ids(position)))
        throw new IllegalStateException(s"dip-mtb-v0: no candidate at position $position")
      val candidate = cohort.members(position)
      val result = preparedQuery
        .core(candidate)
        .getOrElse(throw new IllegalStateException(s"dip-mtb-v0: no candidate at position $position"))
      preparedQuery.explained(cohort.ids(position),candidate,result)
    }
  def scan(
    resources: MTBResources,
    descriptor: MetricDescriptor,
    cohort: Cohort[MTBRepr],
    query: MTBRepr,
    request: MetricRequest
  ): Scan = {
    val preparedQuery = new MTBQuery(resources,query,request)
    val builder = ScoreTable.builder(descriptor,cohort)
    cohort
      .ids
      .indices
      .foreach { position =>
        if (request.eligible(cohort.ids(position)))
          preparedQuery
            .core(cohort.members(position))
            .foreach { result =>
              val scores = result.subScores
              builder.add(position,result.label,scores,scores.map(_.nonEmpty),None)
            }
      }
    new Scan(builder.result(),Nil,positions => explainPositions(cohort,preparedQuery,request,positions))
  }
  def explain(
    resources: MTBResources,
    cohort: Cohort[MTBRepr],
    query: MTBRepr,
    request: MetricRequest,
    positions: IndexedSeq[Int]
  ): IndexedSeq[CandidateScore] =
    explainPositions(
      cohort,
      new MTBQuery(resources,query,request),
      request,
      positions
    )

}

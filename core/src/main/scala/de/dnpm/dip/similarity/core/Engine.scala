package de.dnpm.dip.similarity.core


import java.lang.Double.doubleToRawLongBits
import java.util.concurrent.atomic.AtomicReference
import java.util.{
  Locale,
  ServiceLoader
}
import play.api.libs.json._
import SimilarityEngine._
import scala.collection.immutable.{
  ListMap,
  SeqMap
}
import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.util.Try
import scala.concurrent.{Await,ExecutionContext,Future}
import scala.concurrent.duration.Duration
import Scoring.{
  bits,
  sameScores
}


/** Thread-safe engine: only cohort lookup/preparation take the metric lock; scans may duplicate on misses; the shared LRU holds 32 tables by default (cache.results), with three snapshot attempts. */
final class SimilarityEngine[R,E]
(
  adapter: UseCaseAdapter[R,E],
  metrics: Seq[SimilarityMetric[R]],
  defaultMetric: String,
  limits: Limits
)
{
  private val strategies = AggregationStrategy.registry
  require(metrics.nonEmpty,"Empty metric selection")
  require(
    limits.maxLimit >= 1 && limits.defaultLimit >= 1 && limits.defaultLimit <= limits.maxLimit,
    "Invalid limits"
  )
  private def unique(
    ids: Seq[String],
    context: String
  ): Unit =
    require(
      ids.distinct
        .size == ids.size,
      s"Duplicate $context: ${ids.mkString(",")}"
    )
  unique(metrics.map(_.descriptor.id),"metric id")
  require(metrics.exists(_.descriptor.id == defaultMetric),s"Default metric not selected: $defaultMetric")
  unique(adapter.filters.map(_.id),"filter id")
  // Count bound only: roughly 1 MB per table at 20,000 records, depending on modalities.
  private val cacheSize = sys.props.get(resultCacheProperty)
    .map { value =>
      value.toIntOption.filter(_ >= 0)
        .getOrElse(throw new IllegalArgumentException(
          s"${resultCacheProperty} must be a non-negative integer"
        ))
    }
    .getOrElse(32)
  private val memo = mutable.LinkedHashMap.empty[MemoKey,CachedTable]
  private[core] def cacheEntries: Int =
    memo.synchronized(memo.size)
  private[core] def cachedBytes: Long =
    memo.synchronized(memo.valuesIterator
      .map(_.table.bytes)
      .sum)
  private def get(
    key: MemoKey
  ): Option[CachedTable] = memo.synchronized {
    val value = memo.remove(key)
    value.foreach { cached =>
      memo.put(key,cached)
      ()
    }
    value
  }
  private def put(
    key: MemoKey,
    value: CachedTable
  ): Unit =
    if (cacheSize > 0)
      memo.synchronized {
        memo.remove(key)
        memo.put(key,value)
        while (memo.size > cacheSize) {
          memo.remove(memo.keysIterator.next())
          ()
        }
      }
  private val lightExplanation = Explanation(Vector.empty,Vector.empty,Vector.empty,None)
  private val slots =
    metrics.zipWithIndex
      .map {
      case (metric,slotIndex) => new Slot(metric,slotIndex)
    }
      .toIndexedSeq
  /** Selected metric ids in slot order. */
  val metricIds: IndexedSeq[String] = slots.map(_.metric.descriptor.id)
  /** Immutable configuration with the default metric first. */
  val config: SimilarityConfig = SimilarityConfig(
    Validation.Contract,
    UseCase.withName(adapter.useCase),
    defaultMetric,
    metrics.map(_.descriptor)
      .sortWith { (leftDescriptor,rightDescriptor) =>
        if (leftDescriptor.id == rightDescriptor.id)
          false
        else if (leftDescriptor.id == defaultMetric)
          true
        else if (rightDescriptor.id == defaultMetric)
          false
        else
          Scoring.codePointOrdering.lt(leftDescriptor.id,rightDescriptor.id)
      }
      .toIndexedSeq,
    adapter.filters.toIndexedSeq,
    adapter.constraints.toIndexedSeq,
    limits
  )

  private final class Slot
  (
    val metric: SimilarityMetric[R],
    slotIndex: Int
  )
  {
    val descriptor: MetricDescriptor = metric.descriptor
    val strategy: AggregationStrategy = strategies.getOrElse(
      descriptor.aggregation.kind,
      throw new IllegalArgumentException(s"${descriptor.id}: unknown aggregation ${descriptor.aggregation.kind}")
    )
    private val specs = descriptor.parameters ++ adapter.filters
    private val ids =
      specs.map(_.id)
        .toSet
    unique(specs.map(_.id),s"parameter/filter id in ${descriptor.id}")
    unique(descriptor.modalities.map(_.id),s"modality in ${descriptor.id}")
    unique(descriptor.labels.map(_.id),s"label id in ${descriptor.id}")
    unique(descriptor.labels.map(_.rank.toString),s"label rank in ${descriptor.id}")
    unique(descriptor.presets.map(_.id),s"preset in ${descriptor.id}")
    require(
      descriptor.presets.nonEmpty && descriptor.labels.nonEmpty,
      s"${descriptor.id}: empty presets or labels"
    )
    require(
      descriptor.labels.exists(_.id == descriptor.defaultMinLabel),
      s"${descriptor.id}: ${descriptor.defaultMinLabel}"
    )
    require(
      descriptor.labels.exists(_.rank == descriptor.hitMinRank),
      s"${descriptor.id}: hitMinRank ${descriptor.hitMinRank}"
    )
    require(
      metric.thresholdLabeler.isEmpty || descriptor.aggregation.kind == MetricTotal.kind,
      s"${descriptor.id}: ThresholdLabeler requires METRIC_TOTAL"
    )
    metric.thresholdLabeler.foreach(labeler =>
      require(
        labeler.thresholds.forall { case (labelId,_) => descriptor.labels.exists(_.id == labelId) },
        s"${descriptor.id}: unknown threshold label"
      )
    )
    require(
      descriptor.exhaustive || descriptor.aggregation.kind == MetricTotal.kind,
      s"${descriptor.id}: non-exhaustive aggregation"
    )
    specs.foreach { parameter =>
      require(
        Validation.parameterKinds(parameter.kind),
        s"${descriptor.id}: ${parameter.id}: unknown kind ${parameter.kind}"
      )
      require(
        Validation.value(parameter,parameter.default),
        s"${descriptor.id}: ${parameter.id}: invalid default"
      )
      require(
        parameter.modality.forall(id => descriptor.modalities.exists(_.id == id)),
        s"${descriptor.id}: ${parameter.id}: unknown modality"
      )
      require(
        parameter.enabledWhen.forall(entry => ids(entry.parameter)),
        s"${descriptor.id}: ${parameter.id}: unknown enabledWhen"
      )
    }
    require(
      adapter.filters.forall(parameter => parameter.kind != "WEIGHT_STEP" && parameter.modality.isEmpty),
      s"${descriptor.id}: invalid adapter filter"
    )
    (descriptor.constraints ++ adapter.constraints)
      .foreach(constraint =>
        require(
          constraint.parameters.forall(ids),
          s"${descriptor.id}: unknown constraint parameter ${constraint.parameters.mkString(",")}"
        )
      )
    descriptor.presets.foreach(preset =>
      preset.values
        .foreach {
          case (id,value) =>
            require(ids(id),s"${descriptor.id}: ${preset.id}: unknown parameter $id")
            require(
              Validation.value(
                specs.find(_.id == id)
                  .get,
                value
              ),
              s"${descriptor.id}: ${preset.id}: invalid $id"
            )
        }
    )
    val descriptorErrors: List[String] = strategy.checkDescriptor(descriptor)
    require(descriptorErrors.isEmpty,s"${descriptor.id}: ${descriptorErrors.mkString("; ")}")
    // One prepared cohort per metric; preparation holds the slot lock and blocks its cohort lookups.
    private val prepared = new AtomicReference[Option[(Long,(Cohort[metric.Repr],metric.Prepared))]](None)
    def representation(
      entry: EngineEntry[E]
    ): Option[metric.Repr] =
      entry.reprs(slotIndex)
        .map(_.asInstanceOf[metric.Repr])
    def cohort(
      version: Long,
      entries: IndexedSeq[EngineEntry[E]]
    ): Either[Stale.type,(Cohort[metric.Repr],metric.Prepared)] = synchronized {
      prepared.get() match {
        case Some((cachedVersion,value)) if cachedVersion == version => Right(value)
        case Some((cachedVersion,_)) if cachedVersion > version => Left(Stale)
        case _ =>
          val value = {
            val represented =
              entries.flatMap(entry =>
                representation(entry)
                  .map(entry.patientId -> _)
              )
                .sortBy { case (id,_) => id }(Scoring.codePointOrdering)
            val (patientIds,members) = represented.unzip
            val cohort = Cohort(version,patientIds,members)
            cohort -> metric.prepare(cohort)
          }
          prepared.set(Some(version -> value))
          Right(value)
      }
    }
    def completedChecks(
      value: Map[String,JsValue]
    ): List[String] =
      Validation.constraints(descriptor.constraints ++ adapter.constraints,value) ++
        metric.validate(value) ++ strategy.checkRequest(descriptor,value)
    def validate(
      request: SearchRequest
    ): List[String] = {
      val unknownPreset = request.preset.filterNot(id => descriptor.presets.exists(_.id == id))
        .toList
        .map(id => s"Unbekannte Voreinstellung: $id")
      val unknownIds = request.parameters.keys
        .filterNot(ids)
        .toList
        .sorted(Scoring.codePointOrdering)
        .map(id => s"Unbekannter Parameter: $id")
      val badValues =
        specs.flatMap(parameter =>
          request.parameters.get(parameter.id)
            .flatMap { value =>
              if (parameter.visibility == Visibility.HIDDEN)
                Some(s"Verborgener Parameter darf nicht überschrieben werden: ${parameter.id}")
              else if (!Validation.value(parameter,value))
                Some(s"Ungültiger Wert: ${parameter.id}")
              else
                None
            }
        )
          .toList
      val value = Validation.complete(descriptor,adapter.filters,request.preset,request.parameters)
      val completed =
        if (request.preset.isDefined && unknownPreset.isEmpty && unknownIds.isEmpty && badValues.isEmpty)
          completedChecks(value)
        else
          Nil
      val states = request.featureStates.getOrElse(Map.empty)
      unknownPreset ++ unknownIds ++ badValues ++ completed ++
        states.toSeq
          .sortBy { case (id,_) => id }(Scoring.codePointOrdering)
          .collect {
            case (id,state)
                if state != FeatureState.ON && !descriptor.featureStates.states.contains(state) =>
              s"Unzulässiger Merkmalszustand: $id"
          } ++ List(
          Option.when(states.values
            .count(_ == FeatureState.MUST) > descriptor.featureStates.maxMust)(
            "Zu viele MUST-Merkmale."
          ),
          Option.when(
            request.minLabel.exists(id => !descriptor.labels.exists(_.id == id))
          )("Unbekannte Mindestbewertung."),
          Option.when(
            request.limit.exists(limit => limit < 1 || limit > limits.maxLimit)
          )(s"Die Anzahl muss zwischen 1 und ${limits.maxLimit} liegen.")
        )
          .flatten
    }
    def buildProfile(
      request: SearchRequest,
      query: metric.Repr,
      eligible: String => Boolean
    ): (EffectiveProfile,QueryDescription,MetricRequest) = {
      val preset = request.preset.getOrElse(metric.defaultPreset(query))
      insist(descriptor.presets.exists(_.id == preset),s"invalid default preset $preset")
      val values = Validation.complete(descriptor,adapter.filters,Some(preset),request.parameters)
      val states = request.featureStates.getOrElse(metric.defaultFeatureStates(query,preset))
      val metricRequest = MetricRequest(
        values,
        states,
        request.limit.getOrElse(limits.defaultLimit),
        request.minLabel.getOrElse(descriptor.defaultMinLabel),
        eligible
      )
      val description = metric.queryFeatures(query,metricRequest)
      insist(
        description.features.forall(_.modality.forall(id => descriptor.modalities.exists(_.id == id))),
        "unknown query feature modality"
      )
      insist(
        description.features.map(_.id)
          .distinct
          .size == description.features.size,
        "duplicate query feature id"
      )
      val canonical = Validation.canonical(states,description.features)
      (
        EffectiveProfile(
          descriptor.id,
          preset,
          values,
          canonical,
          metricRequest.minLabel,
          metricRequest.limit
        ),
        description,
        metricRequest.copy(featureStates = canonical)
      )
    }
    private def insist(
      ok: Boolean,
      reason: String
    ): Unit =
      if (!ok)
        throw new IllegalStateException(s"${descriptor.id}: $reason")
    // Catch stack overflow here to report mutually recursive metric extension points consistently.
    private def metricCall[A](
      call: => A
    ): A =
      try call
      catch {
        case _: StackOverflowError =>
          throw new IllegalStateException(s"${descriptor.id}: score, scan and explain call each other")
      }
    private def sameAggregate(
      left: AggregatedRow,
      right: AggregatedRow
    ): Boolean =
      doubleToRawLongBits(left.S) == doubleToRawLongBits(right.S) && bits(left.C) == bits(right.C) &&
        left.perModality.size == right.perModality.size && left.perModality.zip(right.perModality)
          .forall {
            case (leftModality,rightModality) =>
              bits(leftModality.score) == bits(
                rightModality.score
              ) && leftModality.step == rightModality.step && leftModality.weight == rightModality.weight &&
              bits(leftModality.contribution) == bits(rightModality.contribution)
          }
    private def checkShape(
      table: ScoreTable,
      cohort: Cohort[metric.Repr]
    ): Unit = {
      insist(table.version == cohort.version && table.cohortSize == cohort.ids.size,"table cohort/version")
      insist(
        table.modalities == descriptor.modalities.size &&
          table.hasTotal == (descriptor.aggregation.kind == MetricTotal.kind),
        "table descriptor"
      )
    }
    private def checkEligible(
      table: ScoreTable,
      cohort: Cohort[metric.Repr],
      eligible: String => Boolean
    ): Unit =
      (0 until table.size)
        .foreach(row => insist(eligible(cohort.ids(table.position(row))),"ineligible candidate"))
    def features(
      description: QueryDescription,
      profile: EffectiveProfile
    ): IndexedSeq[QueryFeatureView] = description.features.sortWith { (leftFeature,rightFeature) =>
      def position(
        feature: QueryFeature
      ): Int =
        feature.modality
          .map(id => descriptor.modalities.indexWhere(_.id == id))
          .getOrElse(descriptor.modalities.size)
      if (position(leftFeature) != position(rightFeature))
        position(leftFeature) < position(rightFeature)
      else
        Scoring.codePointOrdering.lt(leftFeature.id,rightFeature.id)
    }
      .map(feature =>
        QueryFeatureView(
          feature.id,
          feature.modality,
          feature.display,
          feature.group,
          profile.featureStates.getOrElse(feature.id,FeatureState.ON),
          feature.active,
          feature.settable,
          feature.extra
        )
      )
    def assessable(
      description: QueryDescription
    ): SeqMap[String,Boolean] =
      ListMap.from(
        descriptor.modalities.map(modality =>
          modality.id -> description.features.exists(feature =>
            feature.modality.contains(modality.id) &&
              feature.active
          )
        )
      )
    def warnings(
      warningValues: Seq[Warning]
    ): IndexedSeq[Warning] =
      warningValues.groupBy(_.code)
        .toSeq
        .sortBy { case (id,_) => id }(Scoring.codePointOrdering)
        .map {
          case (_,same) =>
            val warning = same.head
            warning.copy(items =
              warning.items.distinct
                .sorted(Scoring.codePointOrdering)
            )
        }
        .toIndexedSeq
    def view(
      patient: EngineEntry[E],
      query: metric.Repr
    ): IndexPatientView = {
      val request = SearchRequest(
        Validation.Contract,
        UseCase.withName(adapter.useCase),
        patient.patientId,
        Some(descriptor.id),
        None,
        Map.empty,
        None,
        None,
        None
      )
      val (profile,description,_) = buildProfile(request,query,_ => false)
      val defaults = ListMap.from(descriptor.presets.filter(_.hasDefaultFeatureStates)
        .map { preset =>
          val (_,presetDescription,_) = buildProfile(
            request.copy(preset = Some(preset.id)),
            query,
            _ => false
          )
          preset.id -> Validation.canonical(
            metric.defaultFeatureStates(query,preset.id),
            presetDescription.features
          )
        })
      IndexPatientView(
        Validation.Contract,
        request.useCase,
        patient.patientId,
        descriptor.id,
        descriptor.resources,
        profile.preset,
        profile,
        defaults,
        features(description,profile),
        assessable(description),
        description.labelLegend,
        warnings(description.warnings),
        adapter.summary(patient.adapter)
      )
    }
    private def assemble(
      request: SearchRequest,
      withPool: Boolean,
      version: Long,
      entries: IndexedSeq[EngineEntry[E]],
      patient: EngineEntry[E],
      query: metric.Repr
    ): Either[Stale.type,Either[SimilarityError,Assembly[E]]] = {
      // Cache hits still rebuild cohort maps and aggregate every table row: O(cohort), not O(limit).
      val byId =
        entries.filter(entry =>
          representation(entry)
            .isDefined
        )
          .map(entry => entry.patientId -> entry)
          .toMap
      val selectedPreset = request.preset.getOrElse(metric.defaultPreset(query))
      insist(descriptor.presets.exists(_.id == selectedPreset),s"invalid default preset $selectedPreset")
      val values = Validation.complete(descriptor,adapter.filters,Some(selectedPreset),request.parameters)
      val errors =
        if (request.preset.isEmpty)
          completedChecks(values)
        else
          Nil
      if (errors.nonEmpty)
        Right(Left(SimilarityError.Invalid(errors)))
      else {
        val eligible: String => Boolean =
          id =>
            id != patient.patientId && byId.get(id)
              .exists(entry => adapter.admits(entry.adapter,patient.adapter,values))
        val (profile,description,metricRequest) = buildProfile(request,query,eligible)
        cohort(version,entries)
          .map {
            case (cohort,preparedValue) =>
              val key = MemoKey(
                descriptor.id,
                version,
                patient.patientId,
                profile.parameters,
                profile.featureStates,
                if (descriptor.exhaustive)
                  0
                else
                  profile.limit,
                if (descriptor.exhaustive)
                  ""
                else
                  profile.minLabel
              )
              type ExplainRows = IndexedSeq[Int] => Either[SimilarityError,IndexedSeq[CandidateScore]]
              val selected: Either[SimilarityError,(CachedTable,ExplainRows)] =
                get(key) match {
                  case Some(cached) =>
                    checkShape(cached.table,cohort)
                    Right(
                      cached ->
                        ((positions: IndexedSeq[Int]) =>
                          metricCall(metric.explain(cohort,preparedValue,query,metricRequest,positions))
                        )
                    )
                  case None =>
                    metricCall(metric.scan(cohort,preparedValue,query,metricRequest))
                      .map { scan =>
                        checkShape(scan.table,cohort)
                        checkEligible(scan.table,cohort,eligible)
                        val cached = CachedTable(scan.table,scan.warnings)
                        put(key,cached)
                        cached -> ((positions: IndexedSeq[Int]) => Right(metricCall(scan.explain(positions))))
                      }
                }
              selected.flatMap {
                case (cached,explainNow) =>
                  val table = cached.table
                  val rowOf = new mutable.HashMap[String,Int]()
                  val light = (0 until table.size)
                    .map { row =>
                      val id = cohort.ids(table.position(row))
                      rowOf.put(id,row)
                      CandidateScore(
                        id,
                        descriptor.labels(table.labelIndex(row))
                          .id,
                        descriptor.modalities.indices
                          .map { modalityIndex =>
                            ModalityScore(
                              descriptor.modalities(modalityIndex)
                                .id,
                              table.s(row,modalityIndex),
                              table.assessable(row,modalityIndex),
                              modalityIndex,
                              lightExplanation
                            )
                          },
                        table.total(row),
                        None
                      )
                    }
                  val scaled =
                    if (Measure.of(profile.parameters) == Measure.SCALED)
                      cohortScales(request,version,cohort,preparedValue,profile,byId)
                        .map(scaledTotals(light,_,profile,patient.patientId))
                    else
                      None
                  val fused =
                    if (scaled.isDefined)
                      scaled.get
                    else if (Set(Measure.SNF,Measure.SCALED)(Measure.of(profile.parameters)))
                      // The pool grows with the limit, which exhaustive search keys leave out.
                      fusedCache.synchronized(Option(fusedCache.get(key.copy(limit = profile.limit))))
                        .getOrElse {
                          val value = snf(request,cohort,preparedValue,query,profile,light,patient.patientId,byId)
                          fusedCache.synchronized(fusedCache.put(key.copy(limit = profile.limit),value))
                          value
                        }
                    else
                      Map.empty[String,Double]
                  val all = light.map(candidate =>
                    fusedTotal(strategy.aggregate(descriptor,profile.parameters,candidate),fused)
                  )
                  val ranks = descriptor.rankOf
                  val mode =
                    descriptor.presets.find(_.id == profile.preset)
                      .get
                      .sortMode
                  val returnedAggregates = Scoring.sort(
                    descriptor,
                    all.filter(assembly => ranks(assembly.candidate.label) >= ranks(profile.minLabel)),
                    mode
                  )
                    .take(profile.limit)
                  val poolAggregates =
                    if (!withPool || !descriptor.exhaustive)
                      None
                    else
                      strategy.pool(descriptor,profile.parameters,all)
                        .map {
                          case (rows,aggregation) => SelectedPool(rows,aggregation)
                        }
                  Right(Assembly(
                    profile,
                    description,
                    cohort.ids.size,
                    byId,
                    cached,
                    rowOf.toMap,
                    light,
                    all,
                    returnedAggregates,
                    poolAggregates,
                    mode,
                    explainNow,
                    fused
                  ))
              }
          }
      }
    }
    // SNF totals of recent searches, so explanations and repeated searches skip the fusion.
    private val fusedCache =
      new java.util.LinkedHashMap[MemoKey,Map[String,Double]](16,0.75f,true) {
        override def removeEldestEntry(eldest: java.util.Map.Entry[MemoKey,Map[String,Double]]): Boolean =
          size > 32
      }
    // SCALED: per-criterion neighbourhood scales over the whole cohort (mean distance of each patient to its K
    // nearest neighbours), one computation per cohort version and score-relevant parameters.
    private val scaleCache =
      new java.util.concurrent.ConcurrentHashMap[(Long,Map[String,JsValue]),Future[Map[String,Array[Double]]]]()
    /** The cohort scales, computed once per key (None only if the computation failed; the caller then uses the pool). */
    private def cohortScales(
      request: SearchRequest,
      version: Long,
      cohort: Cohort[metric.Repr],
      preparedValue: metric.Prepared,
      profile: EffectiveProfile,
      byId: Map[String,EngineEntry[E]]
    ): Option[Map[String,Array[Double]]] = {
      val weightSpecs = WeightedSum.weightParameters(descriptor)
      // Weights, the measure and eligibility filters do not change the per-criterion scores.
      val ignored = weightSpecs.map(_.id).toSet ++ adapter.filters.map(_.id) + Measure.parameterId
      val key = version -> profile.parameters.filter { case (id,_) => !ignored(id) }
      scaleCache.keySet.removeIf(_._1 != version)
      val future = scaleCache.computeIfAbsent(key,_ => {
        implicit val ec: ExecutionContext = ExecutionContext.global
        // Every criterion on, so that each one is scored; the scales do not depend on the weights.
        val top = JsNumber(descriptor.aggregation.stepWeights.fold(1)(_.size - 1))
        val memberRequest = request.copy(
          preset = Some(profile.preset),
          parameters = request.parameters ++ weightSpecs.map(_.id -> top),
          featureStates = None
        )
        val k = math.min(Snf.K,math.max(cohort.ids.size - 1,1))
        // Content key for the disk copy: any change of patients, representations or score parameters changes it.
        val digest = {
          val sha = java.security.MessageDigest.getInstance("SHA-256")
          def add(text: String): Unit = sha.update((text + "\n").getBytes(java.nio.charset.StandardCharsets.UTF_8))
          add(s"${descriptor.id} K=$k ${Json.stringify(JsObject(key._2.toSeq.sortBy(_._1)))}")
          cohort.ids.foreach(id => { add(id); add(representation(byId(id)).fold("")(_.toString)) })
          sha.digest().map("%02x".format(_)).mkString
        }
        ScaleStore.load(digest).map(Future.successful).getOrElse(
        Future.traverse(cohort.ids)(id => Future {
          Try {
            val repr = representation(byId(id)).get
            val (_,_,metricRequest) = buildProfile(memberRequest,repr,_ != id)
            metricCall(metric.scan(cohort,preparedValue,repr,metricRequest)).toOption.map { scan =>
              val table = scan.table
              id -> descriptor.modalities.indices.map { m =>
                Snf.neighbourMean(
                  Array.tabulate(table.size)(row => table.s(row,m).filter(_ => table.assessable(row,m)).fold(1.0)(1.0 - _)),
                  k
                )
              }.toArray
            }
          }.toOption.flatten
        }).map(_.flatten.toMap)
          .map { scales => ScaleStore.save(digest,scales); scales })
      })
      // Blocking keeps a search independent of cache state; the first SCALED search per key pays N scans.
      Try(Await.result(future,Duration.Inf)).toOption
    }
    /** SCALED with cohort scales: kernel of the index row per weighted criterion, each scaled to its maximum,
      * weighted mean, then scaled to the best candidate. A patient without a scale uses the index patient's. */
    private def scaledTotals(
      light: IndexedSeq[CandidateScore],
      scales: Map[String,Array[Double]],
      profile: EffectiveProfile,
      indexId: String
    ): Map[String,Double] = {
      val weights = WeightedSum.weights(descriptor,profile.parameters)
      val modalities = weights.indices.filter(weights(_) > 0)
      if (light.isEmpty || modalities.isEmpty)
        Map.empty
      else {
        def distance(candidate: CandidateScore,m: Int): Double =
          candidate.modalities(m).s.filter(_ => candidate.modalities(m).assessable).fold(1.0)(1.0 - _)
        val k = math.min(Snf.K,light.size)
        val distances = modalities.map(m => light.map(distance(_,m)).toArray)
        val own = scales.getOrElse(indexId,descriptor.modalities.indices.map(m => Snf.neighbourMean(light.map(distance(_,m)).toArray,k)).toArray)
        val totals = Snf.scaledTotals(
          distances,
          modalities.map(own(_)),
          modalities.map(m => light.map(c => scales.get(c.patientId).fold(own(m))(_(m))).toArray),
          modalities.map(weights(_).toDouble)
        )
        light.indices.map(j => light(j).patientId -> totals(j)).toMap
      }
    }
    private def fusedTotal(
      row: AggregatedRow,
      fused: Map[String,Double]
    ): AggregatedRow =
      fused.get(row.candidate.patientId)
        .fold(row)(total => row.copy(S = total,tie = row.S))   // ties under SNF/SCALED keep the standard order
    /** SNF over the index patient and the best-ranked candidates: per-modality networks from each member's own
      * scan, fused, then the index row rescaled to [0,1]. Candidates outside the pool get total 0. */
    private def snf(
      request: SearchRequest,
      cohort: Cohort[metric.Repr],
      preparedValue: metric.Prepared,
      query: metric.Repr,
      profile: EffectiveProfile,
      light: IndexedSeq[CandidateScore],
      indexId: String,
      byId: Map[String,EngineEntry[E]]
    ): Map[String,Double] = {
      val weights = WeightedSum.weights(descriptor,profile.parameters)
      val modalities = weights
        .zipWithIndex
        .collect { case (weight,index) if weight > 0 => index }
      val base = light.map(strategy.aggregate(descriptor,profile.parameters,_))
      // ponytail: one cohort scan per pool member, O(pool × cohort); cache per index patient if it gets slow.
      val pool = Scoring.sort(descriptor,base,SortMode.SCORE)
        .take(math.max(profile.limit,Snf.PoolSize))
        .map(_.candidate.patientId)
      if (pool.size < 2 || modalities.isEmpty)
        Map.empty
      else {
        val members = Vector(None) ++ pool.map(Some(_))
        val n = members.size
        // s(i)(j)(m): member i as query, member j as candidate, modality m; None when not assessable.
        val positions = members.map(member => cohort.ids.indexOf(member.getOrElse(indexId)))
        def poolScores(
          memberQuery: metric.Repr,
          memberRequest: MetricRequest,
          own: Int
        ): Map[Int,IndexedSeq[Option[Double]]] = {
          val others = positions.filter(_ != own)
          def explained(subset: IndexedSeq[Int]): Option[IndexedSeq[CandidateScore]] =
            Try(metricCall(metric.explain(cohort,preparedValue,memberQuery,memberRequest,subset))).toOption
              .flatMap(_.toOption)
          // Only the pool positions; when the metric rejects one (filtered for this query), explain them singly
          // and treat the rejected ones as not comparable.
          val scored: IndexedSeq[(Int,CandidateScore)] =
            explained(others).map(others.zip(_))
              .getOrElse(others.flatMap(position => explained(Vector(position)).flatMap(_.headOption).map(position -> _)))
          scored.map { case (position,candidate) =>
            position -> modalities.map(m => candidate.modalities(m)).map(value => value.s.filter(_ => value.assessable))
          }.toMap
        }
        implicit val ec: ExecutionContext = ExecutionContext.global
        // s(i)(j)(m): member i as query, member j as candidate, modality m; None when not assessable.
        val scores: IndexedSeq[IndexedSeq[IndexedSeq[Option[Double]]]] = Await.result(
          Future.traverse(members.zip(positions)) { case (member,own) =>
            Future {
              val (memberQuery,memberRequest) = member match {
                case None => query -> buildProfile(request,query,_ => true)._3
                case Some(id) =>
                  val repr = representation(byId(id)).get
                  repr -> buildProfile(request.copy(featureStates = None),repr,_ => true)._3
              }
              val row = poolScores(memberQuery,memberRequest,own)
              positions.map(position => row.getOrElse(position,modalities.map(_ => None)))
            }
          },
          Duration.Inf
        )
        val networks = modalities.indices.map { m =>
          val distance = Array.tabulate(n,n) { (i,j) =>
            if (i == j) 0.0
            else {
              // Symmetrized like affinityMatrix; a criterion missing in both directions counts as distance 1.
              val known = Seq(scores(i)(j)(m),scores(j)(i)(m)).flatten
              1.0 - (if (known.isEmpty) 0.0 else known.sum / known.size)
            }
          }
          Snf.affinity(distance,math.min(Snf.K,n - 1))
        }
        val fused =
          if (Measure.of(profile.parameters) == Measure.SCALED)
            Array(Snf.scaledRow(networks,modalities.map(weights(_).toDouble)))
          else
            Snf.fuse(networks,math.min(Snf.K,n - 1))
        val top = (1 until n).map(fused(0)(_)).max
        light.map(_.patientId -> 0.0).toMap ++
          pool.zipWithIndex.map { case (id,j) => id -> fused(0)(j + 1) / top }
      }
    }
    private def verified(
      assembly: Assembly[E],
      positions: IndexedSeq[Int],
      parameters: Map[String,JsValue]
    ): Either[SimilarityError,Map[String,AggregatedRow]] =
      (if (positions.isEmpty)
         Right(Vector.empty[CandidateScore])
       else
         assembly.explainNow(positions))
        .map { candidates =>
          insist(candidates.size == positions.size,"explained row count")
          candidates.zip(positions)
            .map {
              case (candidate,position) =>
                val row = assembly.rowOf.getOrElse(
                  candidate.patientId,
                  throw new IllegalStateException(s"${descriptor.id}: unknown explained candidate")
                )
                insist(
                  assembly.cached.table.position(row) == position && sameScores(
                    candidate,
                    assembly.light(row)
                  ),
                  "explained scores differ from table"
                )
                val explainedAggregate = fusedTotal(strategy.aggregate(descriptor,parameters,candidate),assembly.fused)
                insist(explainedAggregate.candidate eq candidate,"explained aggregate changes its candidate")
                val expected =
                  if (parameters == assembly.profile.parameters)
                    assembly.all(row)
                  else
                    strategy.aggregate(descriptor,parameters,assembly.light(row))
                insist(
                  sameAggregate(explainedAggregate,expected),
                  "explained aggregate differs from light aggregate"
                )
                candidate.patientId -> explainedAggregate
            }
            .toMap
        }
    private def row(
      assembly: Assembly[E],
      value: AggregatedRow,
      rank: Int
    ): Row = {
      val modalities = value.candidate.modalities.zip(value.perModality)
        .map {
          case (modality,aggregate) =>
            ModalityResult(
              modality.modality,
              modality.order,
              modality.s,
              aggregate.score,
              modality.assessable,
              aggregate.step,
              aggregate.weight,
              aggregate.contribution,
              modality.explanation
            )
        }
      Row(
        value.candidate.patientId,
        rank,
        value.candidate.label,
        value.S,
        value.C,
        value.candidate.explanation,
        modalities,
        adapter.summary(assembly.byId(value.candidate.patientId)
          .adapter)
      )
    }
    def search(
      request: SearchRequest,
      version: Long,
      entries: IndexedSeq[EngineEntry[E]],
      patient: EngineEntry[E],
      query: metric.Repr
    ): Either[Stale.type,Either[SimilarityError,SearchResult]] =
      assemble(
        request,
        true,
        version,
        entries,
        patient,
        query
      )
        .map(_.flatMap { assembly =>
          val profile = assembly.profile
          val description = assembly.description
          val emitted =
            (assembly.returned ++ assembly.pool.toIndexedSeq
              .flatMap(_.rows))
              .map(aggregateRow => assembly.cached.table.position(assembly.rowOf(aggregateRow.candidate.patientId)))
              .distinct
              .sorted
          verified(assembly,emitted,profile.parameters)
            .map { values =>
              def rows(
                rowsToRender: IndexedSeq[AggregatedRow]
              ): IndexedSeq[CompactRow] = rowsToRender.zipWithIndex
                .map {
                  case (aggregateRow,slotIndex) =>
                    CompactRow.of(row(assembly,values(aggregateRow.candidate.patientId),slotIndex + 1))
                }
              val returned = rows(assembly.returned)
              val pool = assembly.pool.map {
                case SelectedPool(rowsToRender,data) =>
                  val ids =
                    rowsToRender.map(_.candidate.patientId)
                      .toSet
                  Pool(
                    rows(Scoring.sort(descriptor,rowsToRender,assembly.mode)),
                    Scoring.counts(
                      descriptor,
                      assembly.all.filterNot(aggregateRow => ids(aggregateRow.candidate.patientId))
                    ),
                    Some(data)
                  )
              }
              val ranks = descriptor.rankOf
              SearchResult(
                Validation.Contract,
                request.useCase,
                patient.patientId,
                descriptor.id,
                descriptor.resources,
                profile,
                features(description,profile),
                assessable(description),
                description.labelLegend,
                Counts(
                  assembly.cohortSize - 1,
                  Option.when(descriptor.exhaustive)(assembly.all.size),
                  returned.size,
                  Option.when(descriptor.exhaustive)(Scoring.counts(descriptor,assembly.all))
                ),
                Option.when(descriptor.exhaustive)(adapter.overview(
                  assembly.all.filter(aggregateRow => ranks(aggregateRow.candidate.label) >= descriptor.hitMinRank)
                    .map(aggregateRow =>
                      assembly.byId(aggregateRow.candidate.patientId)
                        .adapter
                    )
                )),
                pool,
                returned,
                warnings(description.warnings ++ assembly.cached.warnings)
              )
            }
        })
    private def ranked(
      values: SeqMap[String,JsValue],
      rerank: Map[String,JsValue]
    ): SeqMap[String,JsValue] =
      ListMap.from(values.iterator
        .map {
          case (id,value) =>
            id -> rerank.get(id)
              .fold(value)(overrideValue =>
                descriptor.parameters.find(_.id == id)
                  .get
                  .options.get
                  .find(_.value == overrideValue)
                  .get
                  .value
              )
        })
    def validateExplanation(
      request: ExplanationRequest
    ): List[String] = {
      val errors =
        validate(request.search) ++ request.rerank.toSeq
          .sortBy { case (id,_) => id }(Scoring.codePointOrdering)
          .flatMap {
            case (id,value) =>
              descriptor.parameters.find(profile => profile.id == id && profile.kind == "WEIGHT_STEP") match {
                case None => List(s"Unbekannter Gewichtsparameter: $id")
                case Some(profile) if !profile.options.exists(_.exists(_.value == value)) =>
                  List(s"Ungültiger Wert: $id")
                case _ => Nil
              }
          }
      if (errors.nonEmpty || request.search.preset.isEmpty)
        errors
      else
        strategy.checkRequest(
          descriptor,
          ranked(
            Validation
              .complete(descriptor,adapter.filters,request.search.preset,request.search.parameters),
            request.rerank
          )
        )
    }
    def explain(
      request: ExplanationRequest,
      version: Long,
      entries: IndexedSeq[EngineEntry[E]],
      patient: EngineEntry[E],
      query: metric.Repr
    ): Either[Stale.type,Either[SimilarityError,ExplanationResult]] =
      assemble(
        request.search,
        request.rerank.nonEmpty,
        version,
        entries,
        patient,
        query
      )
        .map(_.flatMap { assembly =>
          val parameters = ranked(assembly.profile.parameters,request.rerank)
          val errors =
            if (request.rerank.nonEmpty)
              strategy.checkRequest(descriptor,parameters)
            else
              Nil
          if (errors.nonEmpty)
            Left(SimilarityError.Invalid(errors))
          else if (request.rerank.nonEmpty && assembly.pool.isEmpty)
            Left(SimilarityError.Invalid(List("Für diese Suche ist keine lokale Neusortierung möglich.")))
          else {
            val ranks = descriptor.rankOf
            val visible =
              if (request.rerank.isEmpty)
                assembly.returned
              else
                Scoring.sort(
                  descriptor,
                  assembly.pool.get
                    .rows.map(aggregateRow =>
                    strategy.aggregate(descriptor,parameters,aggregateRow.candidate)
                  )
                    .filter(aggregateRow => ranks(aggregateRow.candidate.label) >= ranks(assembly.profile.minLabel)),
                  assembly.mode
                )
                  .take(assembly.profile.limit)
            val slotIndex = visible.indexWhere(_.candidate.patientId == request.patientId)
            if (slotIndex < 0)
              Left(SimilarityError.NotFound("Vergleichsfall nicht in der Ergebnisliste."))
            else
              verified(
                assembly,
                Vector(assembly.cached.table.position(assembly.rowOf(request.patientId))),
                parameters
              )
                .map { values =>
                  insist(
                    sameAggregate(values(request.patientId),visible(slotIndex)),
                    "explained aggregate differs from visible aggregate"
                  )
                  ExplanationResult(
                    Validation.Contract,
                    request.search.useCase,
                    patient.patientId,
                    descriptor.id,
                    assembly.profile.copy(parameters = parameters),
                    row(assembly,values(request.patientId),slotIndex + 1)
                  )
                }
          }
        })
  }

  /** Projects a record once for all selected metrics, retaining each metric's representation failure separately. */
  def entry(
    record: R
  ): EngineEntry[E] = {
    val entry = adapter.entry(record)
    val representations =
      slots.map(slot => Try(slot.metric.represent(record)))
        .toVector
    EngineEntry(
      adapter.patientId(record),
      entry,
      representations.map(_.toOption),
      representations.map(_.failed.toOption)
    )
  }
  /** Binds a versioned source to a synchronous service; adapter and metric calls must be thread-safe. */
  def bind(
    source: CohortSource[EngineEntry[E]]
  ): SimilarityService[SimilarityEngine.Id] =
    new SimilarityService[SimilarityEngine.Id] {
      def config: SimilarityConfig =
        SimilarityEngine.this.config
      private def bounded[A](
        result: Either[SimilarityError,A]
      ): Either[SimilarityError,A] =
        result.left
          .map {
            case SimilarityError.Invalid(issues) => SimilarityError.Invalid(Validation.limitIssues(issues))
            case error => error
          }
      private def selectSlot(
        id: Option[String]
      ): Either[SimilarityError,Slot] =
        slots
          .find(_.descriptor.id == id.getOrElse(defaultMetric))
          .toRight(SimilarityError.Invalid(List(s"Unbekannte Metrik: ${id.getOrElse(defaultMetric)}")))
      private def snapshot(
        patientId: String
      ): Either[SimilarityError,Snapshot[E]] =
        source.snapshot
          .toRight(SimilarityError.NotReady)
          .flatMap {
            case (value,entries) =>
              entries.find(_.patientId == patientId)
                .toRight(SimilarityError.NotFound(s"Patient nicht gefunden: $patientId"))
                .map(entry => Snapshot(value,entries,entry))
          }
      def indexPatient(
        patientId: String,
        metric: Option[String],
        user: String
      ): Either[SimilarityError,IndexPatientView] =
        for {
          slot <- selectSlot(metric)
          snapshotValue <- snapshot(patientId)
          query <- slot.representation(snapshotValue.patient)
            .toRight(SimilarityError.Invalid(List("Für diese Metrik fehlt die Patientendarstellung.")))
        } yield slot.view(snapshotValue.patient,query)
      private def run[A](
        request: SearchRequest
      )(
          check: Slot => List[String]
      )(
          go: (Slot,Long,IndexedSeq[EngineEntry[E]],EngineEntry[E]) => Either[
            Stale.type,
            Either[SimilarityError,A]
          ]
      ): Either[SimilarityError,A] = bounded {
        if (request.contract != Validation.Contract)
          Left(SimilarityError.Incompatible(List(Validation.Contract)))
        else if (request.useCase.toString != adapter.useCase)
          Left(SimilarityError.Invalid(List("Der Anwendungsfall stimmt nicht überein.")))
        else
          for {
            slot <- selectSlot(request.metric)
            _ <- {
              val errors = check(slot);
              if (errors.isEmpty)
                Right(())
              else
                Left(SimilarityError.Invalid(errors))
            }
            result <- {
              def attempt(
                remaining: Int
              ): Either[SimilarityError,A] =
                for {
                  snapshotValue <- snapshot(request.indexPatientId)
                  value <-
                    go(slot,snapshotValue.version,snapshotValue.entries,snapshotValue.patient) match {
                      case Right(result) => result
                      case Left(Stale) if remaining > 1 => attempt(remaining - 1)
                      case Left(Stale) =>
                        throw new IllegalStateException(s"${slot.descriptor
                            .id}: stale cohort after 3 snapshot attempts")
                    }
                } yield value
              // Three attempts tolerate racing updates without unbounded retries under sustained writes.
              attempt(3)
            }
          } yield result
      }
      def search(
        request: SearchRequest,
        user: String
      ): Either[SimilarityError,SearchResult] =
        run(request)(_.validate(request)) { (slot,version,entries,patient) =>
          slot.representation(patient)
            .toRight(SimilarityError.Invalid(List(
              "Für diese Metrik fehlt die Patientendarstellung."
            ))) match {
            case Left(error) => Right(Left(error))
            case Right(query) => slot.search(request,version,entries,patient,query)
          }
        }
      def explain(
        request: ExplanationRequest,
        user: String
      ): Either[SimilarityError,ExplanationResult] =
        run(request.search)(_.validateExplanation(request)) { (slot,version,entries,patient) =>
          slot.representation(patient)
            .toRight(SimilarityError.Invalid(List(
              "Für diese Metrik fehlt die Patientendarstellung."
            ))) match {
            case Left(error) => Right(Left(error))
            case Right(query) => slot.explain(request,version,entries,patient,query)
          }
        }
    }
}
/** Constructs engines from build-time providers and site selection properties. */
object SimilarityEngine
{
  private final case class SelectedPool
  (
    rows: IndexedSeq[AggregatedRow],
    aggregation: JsObject
  )
  private final case class Snapshot[E]
  (
    version: Long,
    entries: IndexedSeq[EngineEntry[E]],
    patient: EngineEntry[E]
  )

  private final case class CachedTable
  (
    table: ScoreTable,
    warnings: List[Warning]
  )
  private final case class Assembly[E]
  (
    profile: EffectiveProfile,
    description: QueryDescription,
    cohortSize: Int,
    byId: Map[String,EngineEntry[E]],
    cached: CachedTable,
    rowOf: Map[String,Int],
    light: IndexedSeq[CandidateScore],
    all: IndexedSeq[AggregatedRow],
    returned: IndexedSeq[AggregatedRow],
    pool: Option[SelectedPool],
    mode: SortMode.Value,
    explainNow: IndexedSeq[Int] => Either[SimilarityError,IndexedSeq[CandidateScore]],
    // SNF totals by patient id; empty for every other measure.
    fused: Map[String,Double]
  )
  private final case class MemoKey
  (
    metric: String,
    version: Long,
    patient: String,
    parameters: Map[String,JsValue],
    states: Map[String,FeatureState.Value],
    limit: Int,
    minLabel: String
  )
  private case object Stale
  private val metricsSuffix = ".metrics"
  private val defaultMetricSuffix = ".metric.default"
  private val resultCacheProperty = "dnpm.dip.similarity.cache.results"
  /** Identity effect without adding a cats dependency to core. */
  type Id[A] = A
  /** Compatibility alias for the synchronous effect. */
  type Now[A] = Id[A]
  /** Loads selected metrics; multiple metrics require an explicit default. Provider failures prevent service initialization (HTTP 503). */
  def load[R,E](
    adapter: UseCaseAdapter[R,E]
  ): SimilarityEngine[R,E] = {
    val prefix = s"dnpm.dip.similarity.${adapter.useCase.toLowerCase(Locale.ROOT)}"
    val providers =
      ServiceLoader.load(classOf[SimilarityMetricProvider[_]])
        .iterator
        .asScala
        .toSeq
        .sortBy(_.getClass.getName)(Scoring.codePointOrdering)
    val metrics = providers.filter(_.useCase == adapter.useCase)
      .flatMap(_.asInstanceOf[SimilarityMetricProvider[R]]
        .metrics)
    require(
      metrics.map(_.descriptor.id)
        .distinct
        .size == metrics.size,
      s"Duplicate metric ids: ${metrics.map(_.descriptor.id).mkString(",")}"
    )
    val selected = sys.props.get(prefix + metricsSuffix)
      .map { raw =>
        val ids =
          raw.split(",")
            .map(_.trim)
            .filter(_.nonEmpty)
            .toSet
        ids.foreach(id => require(metrics.exists(_.descriptor.id == id),s"Unknown metric: $id"))
        require(ids.nonEmpty,s"Empty metric selection: $raw")
        metrics.filter(metric => ids(metric.descriptor.id))
      }
      .getOrElse(metrics)
    val defaultProperty = prefix + defaultMetricSuffix
    val defaultMetric = sys.props.get(defaultProperty).getOrElse {
      require(selected.size == 1,s"Set $defaultProperty when the selected metric count is ${selected.size}")
      selected.head.descriptor.id
    }
    new SimilarityEngine(
      adapter,
      selected,
      defaultMetric,
      Limits()
    )
  }
}

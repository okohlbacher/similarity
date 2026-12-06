package de.dnpm.dip.similarity.core


import java.lang.Double.doubleToRawLongBits
import play.api.libs.json._
import scala.util.{
  Random,
  Try
}
import Scoring.{
  bits,
  sameScores
}


/** Shared executable laws, deliberately independent of a test framework. */
object MetricLaws
{
  private[core] val rowSampleProperty = "dnpm.dip.similarity.laws.rows"
  private val legacyRowSampleProperty = "similarity.laws.rows"
  private implicit val modalityWrites: OWrites[ModalityScore] = Json.writes[ModalityScore]
  private implicit val candidateWrites: OWrites[CandidateScore] = Json.writes[CandidateScore]
  private def sameTable(
    left: ScoreTable,
    right: ScoreTable
  ): Boolean =
    left.version == right.version && left.cohortSize == right.cohortSize &&
      left.modalities == right.modalities && left.hasTotal == right.hasTotal && left.size == right.size &&
      (0 until left.size)
        .forall { i =>
          left.position(i) == right.position(i) && left.labelIndex(i) == right.labelIndex(i) &&
          bits(left.total(i)) == bits(right.total(i)) && (0 until left.modalities)
            .forall(k =>
              bits(left.s(i,k)) == bits(right.s(i,k)) && left.assessable(i,k) == right.assessable(i,k)
            )
        }
  private def sameCandidate(
    left: CandidateScore,
    right: CandidateScore
  ): Boolean =
    sameScores(left,right) && Json.stringify(Json.toJson(left)) == Json.stringify(Json.toJson(right))

  // Play JSON normalises signed zero, so retain the numerical identity check as well.
  private def sameRow(
    left: CompactRow,
    right: CompactRow
  ): Boolean =
    Json.stringify(Json.toJson(left)) == Json.stringify(Json.toJson(right)) &&
      doubleToRawLongBits(left.S) == doubleToRawLongBits(right.S) && bits(left.C) == bits(right.C) &&
      left.modalities.zip(right.modalities)
        .forall {
          case (x,y) =>
            bits(x.s) == bits(y.s) && bits(x.g) == bits(y.g) && bits(x.contribution) == bits(y.contribution)
        }

  // Both engine paths use CompactRow.of; check notes independently so a broken
  // projection cannot agree with itself and silently erase in-row evidence.
  private def sameNotes(
    explained: Row,
    listed: CompactRow
  ): Boolean = {
    def notes(
      e: Explanation
    ): IndexedSeq[RowNote] =
      e.notes.filter(_.inRow)
        .map(n => RowNote(n.text,n.tone))
    explained.explanation.map(notes) == listed.rowItems.map(_.notes) &&
    explained.modalities.zip(listed.modalities)
      .forall {
        case (e,request) => notes(e.explanation) == request.rowItems.notes
      }
  }
  private def preservesNotes(
    row: Row
  ): Boolean = {
    // Exercise projection even for metrics whose notes are all hidden in rows.
    def visible(
      e: Explanation
    ): Explanation =
      e.copy(notes = e.notes.map(_.copy(inRow = true)))
    val probe = row.copy(
      explanation = row.explanation.map(visible),
      modalities = row.modalities.map(m => m.copy(explanation = visible(m.explanation)))
    )
    sameNotes(probe,CompactRow.of(probe))
  }

  def explainedRows(
    service: SimilarityService[SimilarityEngine.Id],
    request: SearchRequest,
    result: SearchResult
  ): IndexedSeq[Row] =
    result.results.map(row =>
      service.explain(ExplanationRequest.of(request,Map.empty,row.patientId),"laws")
        .fold(e => throw new IllegalStateException(s"Explanation failed: $e"),_.row)
    )

  private[core] def rowsLaws(
    service: SimilarityService[SimilarityEngine.Id],
    request: SearchRequest,
    result: SearchResult,
    descriptor: MetricDescriptor,
    seed: Long
  ): List[String] = {
    val errors = List.newBuilder[String]
    val random =
      new Random(seed ^ Json.stringify(Json.toJson(request))
        .hashCode.toLong)
    def sampled(
      rows: IndexedSeq[CompactRow]
    ): IndexedSeq[CompactRow] = {
      sys.props.get(rowSampleProperty)
        .orElse(sys.props.get(legacyRowSampleProperty))
        .getOrElse("3") match {
        case "all" => rows
        case value =>
          val k = value.toIntOption.filter(_ >= 0)
            .getOrElse(throw new IllegalArgumentException(s"$rowSampleProperty must be non-negative or all"))
          val indices =
            if (rows.isEmpty)
              Vector.empty
            else
              (Vector(0,rows.size - 1) ++ random.shuffle((1 until rows.size - 1)
                .toVector)
                .take(k))
                .distinct
                .sorted
          indices.map(rows)
      }
    }
    def visible(
      rows: IndexedSeq[CompactRow],
      ranked: EffectiveProfile,
      rerank: Map[String,JsValue]
    ): Unit =
      sampled(rows)
        .foreach { row =>
          service.explain(ExplanationRequest.of(request,rerank,row.patientId),"laws") match {
            case Right(e)
                if Json.stringify(Json.toJson(e.request)) == Json.stringify(Json.toJson(ranked)) &&
                  sameRow(CompactRow.of(e.row),row) && sameNotes(e.row,row) && preservesNotes(e.row) =>
              ()
            case _ => errors += "law 5/6: explained row differs from visible row"
          }
        }
    def absent(
      id: String,
      rerank: Map[String,JsValue] = Map.empty
    ): Unit =
      service.explain(ExplanationRequest.of(request,rerank,id),"laws") match {
        case Left(_: SimilarityError.NotFound) => ()
        case _ => errors += "law 7: invisible candidate was not NotFound"
      }
    visible(result.results,result.request,Map.empty)
    absent(request.indexPatientId)
    result.pool.foreach { pool =>
      pool.entries.find(row => !result.results.exists(_.patientId == row.patientId))
        .foreach(row => absent(row.patientId))
      val next = descriptor.parameters.filter(_.kind == "WEIGHT_STEP")
        .iterator
        .flatMap { parameter =>
          val options = parameter.options.get
          options.lift(options.indexWhere(_.value == result.request.parameters(parameter.id)) + 1)
            .map(o => parameter.id -> o.value)
        }
        .find {
          case (id,v) =>
            AggregationStrategy.registry(descriptor.aggregation.kind)
              .checkRequest(descriptor,result.request.parameters.updated(id,v))
              .isEmpty
        }
      next.foreach {
        case (id,v) =>
          val ranked = result.request.copy(parameters = result.request.parameters.updated(id,v))
          val ranks = descriptor.rankOf
          val rows = WeightedSum.rerank(descriptor,pool.entries,ranked)
            .filter(x => ranks(x.label) >= ranks(ranked.minLabel))
            .take(ranked.limit)
            .zipWithIndex
            .map {
              case (x,i) => x.copy(rank = i + 1)
            }
          val rerank = Map(id -> v)
          visible(rows,ranked,rerank)
          absent(request.indexPatientId,rerank)
          pool.entries.find(row => !rows.exists(_.patientId == row.patientId))
            .foreach(row => absent(row.patientId,rerank))
      }
    }
    if (result.pool.isEmpty) {
      val rerank = descriptor.parameters.find(_.kind == "WEIGHT_STEP")
        .map(parameter => Map(parameter.id -> result.request.parameters(parameter.id)))
        .getOrElse(Map("unknown" -> JsNumber(1)))
      service.explain(ExplanationRequest.of(request,rerank,request.indexPatientId),"laws") match {
        case Left(_: SimilarityError.Invalid) => ()
        case _ => errors += "law 7: rerank without pool was not Invalid"
      }
    }
    errors.result()
  }

  def check[R,E](
    adapter: UseCaseAdapter[R,E],
    metric: SimilarityMetric[R],
    records: IndexedSeq[R],
    seed: Long
  ): List[String] = {
    val violations = List.newBuilder[String]
    val random = new Random(seed)
    val descriptor = metric.descriptor
    def service(
      sourceRecords: IndexedSeq[R]
    ): SimilarityService[SimilarityEngine.Id] = {
      val engine =
        new SimilarityEngine(adapter,Seq(metric),descriptor.id,Limits(Int.MaxValue,Int.MaxValue))
      val entries =
        sourceRecords.map(engine.entry)
          .sortBy(_.patientId)(Scoring.codePointOrdering)
      engine.bind(new CohortSource[EngineEntry[E]] {
        def snapshot: Option[(Long,IndexedSeq[EngineEntry[E]])] =
          Some(1L -> entries)
      })
    }
    try {
      Try {
        val cohort = Cohort(1L,records.map(adapter.patientId),records.map(metric.represent))
        val prepared = metric.prepare(cohort)
        val adapterEntries = records.map(rec => adapter.patientId(rec) -> adapter.entry(rec))
        val adapterById = adapterEntries.toMap
        def compact(
          query: metric.Repr,
          metricRequest: MetricRequest
        ): Unit = {
          val reference = metric.score(cohort,prepared,query,metricRequest)
          val scanned = metric.scan(cohort,prepared,query,metricRequest)
          (reference,scanned) match {
            case (Right(expected),Right(scan)) =>
              val table = ScoreTable.from(descriptor,cohort,expected)
              if (!sameTable(table,scan.table) || expected.warnings != scan.warnings)
                violations += "law 1: scan differs from score"
              val positions = random.shuffle(table.positionsInOrder)
                .take(random.nextInt(table.size + 1))
              val byPosition =
                table.positionsInOrder.zip(expected.candidates)
                  .toMap
              val expectedRows = positions.map(byPosition)
              metric.explain(cohort,prepared,query,metricRequest,positions) match {
                case Right(actual)
                    if actual.size == expectedRows.size && actual.zip(expectedRows)
                      .forall {
                        case (x,y) => sameCandidate(x,y)
                      } =>
                  ()
                case _ => violations += "law 2: explain differs from score"
              }
              val within = scan.explain(positions)
              if (
                within.size != expectedRows.size || !within.zip(expectedRows)
                  .forall {
                    case (x,y) => sameCandidate(x,y)
                  }
              )
                violations += "law 2: scan explainer differs from score"
            case (Left(x),Left(y)) if x == y => ()
            case _ => violations += "law 1: scan and score disagree on failure"
          }
        }
        val referenceService = service(records)
        val shuffledService = service(random.shuffle(records))
        records.sortBy(adapter.patientId)(Scoring.codePointOrdering)
          .take(5)
          .foreach { query =>
            val queryId = adapter.patientId(query)
            val queryEntry = adapterById(queryId)
            descriptor.presets.foreach { preset =>
              val request = SearchRequest(
                Validation.Contract,
                UseCase.withName(adapter.useCase),
                adapter.patientId(query),
                Some(descriptor.id),
                Some(preset.id),
                Map.empty,
                Some(Map.empty),
                Some(descriptor.labels.minBy(_.rank)
                  .id),
                Some(Int.MaxValue)
              )
              val queryRepresentation = metric.represent(query)
              val values = Validation.complete(
                descriptor,
                adapter.filters,
                request.preset,
                request.parameters
              )
              val eligible: String => Boolean =
                id =>
                  id != queryId && adapterById.get(id)
                    .exists(rec => adapter.admits(rec,queryEntry,values))
              compact(
                queryRepresentation,
                MetricRequest(values,Map.empty,Int.MaxValue,request.minLabel.get,eligible)
              )
              val first = referenceService.search(request,"laws")
              (0 until 2)
                .foreach { _ =>
                  if (
                    first.map(x => Json.stringify(Json.toJson(x))) != referenceService.search(request,"laws")
                      .map(x => Json.stringify(Json.toJson(x)))
                  )
                    violations += "law 3: miss/hit/hit differ"
                }
              val second = shuffledService.search(request,"laws")
              if (first.map(Json.toJson(_)) != second.map(Json.toJson(_)))
                violations += s"${preset.id}: nondeterministic result"
              first match {
                case Left(e) => violations += s"${preset.id}: search failed: $e"
                case Right(result) =>
                  rowsLaws(referenceService,request,result,descriptor,seed)
                    .foreach(violations += _)
                  if (
                    descriptor.exhaustive &&
                    !descriptor.aggregation.localRerankBlockedBy
                      .exists(id =>
                        result.request.parameters.get(id)
                          .contains(JsBoolean(true))
                      )
                  ) {
                    val eligible = adapterEntries.count {
                      case (id,rec) =>
                        id != queryId && adapter.admits(rec,queryEntry,result.request.parameters)
                    }
                    if (result.counts.eligible != Some(eligible))
                      violations += s"${preset.id}: incomplete exhaustive result"
                  }
                  if (descriptor.aggregation.kind == WeightedSum.kind) {
                    val weights = WeightedSum.weightParameters(descriptor)
                    val max = descriptor.aggregation.stepWeights.get
                      .size - 1
                    val vectors =
                      (0 until 20)
                        .map { _ =>
                          val v = weights.map(_ => random.nextInt(max + 1))
                          if (v.forall(_ == 0))
                            v.updated(0,max)
                          else
                            v
                        } ++ weights.indices
                        .map(i =>
                          weights.indices
                            .map(j =>
                              if (i == j)
                                max
                              else
                                0
                            )
                        )
                    val labels =
                      result.results.map(x => x.patientId -> x.label)
                        .toMap
                    vectors.foreach { vector =>
                      val overrides =
                        weights.zip(vector)
                          .map {
                            case (parameter,v) => parameter.id -> JsNumber(BigDecimal(v))
                          }
                          .toMap
                      referenceService.search(request.copy(parameters = overrides),"laws") match {
                        case Right(changed) =>
                          val shared =
                            changed.results.map(x => x.patientId -> x.label)
                              .toMap
                          if (
                            shared.exists {
                              case (id,label) =>
                                labels.get(id)
                                  .exists(_ != label)
                            }
                          )
                            violations += s"${preset.id}: labels depend on weights"
                        case Left(e) => violations += s"${preset.id}: weight vector rejected: $e"
                      }
                    }
                  }
              }
            }
            (0 until 5)
              .foreach { _ =>
                val queryRepresentation = metric.represent(query)
                val preset = descriptor.presets(random.nextInt(descriptor.presets.size))
                val overrides =
                  (descriptor.parameters ++ adapter.filters)
                    .filterNot(_.visibility == Visibility.HIDDEN)
                    .map { spec =>
                      val value: JsValue =
                        spec.kind match {
                          case "BOOLEAN" => JsBoolean(random.nextBoolean())
                          case "ENUM" | "WEIGHT_STEP" =>
                            val options = spec.options.get;
                            options(random.nextInt(options.size))
                              .value
                          case "INTEGER" =>
                            val lo =
                              spec.min.getOrElse(0.0)
                                .toInt
                            JsNumber(
                              BigDecimal(lo + random.nextInt((spec.max.getOrElse(10.0)
                                .toInt - lo + 1)
                                .max(1)))
                            )
                          case "NUMBER" =>
                            JsNumber(BigDecimal(
                              spec.min.getOrElse(0.0) +
                                random.nextDouble() * (spec.max.getOrElse(1.0) - spec.min.getOrElse(0.0))
                            ))
                          case "STRING_LIST" =>
                            Json.toJson(Vector.fill(random.nextInt(3))(s"law-${random.nextInt(100)}"))
                          case _ => spec.default
                        }
                      spec.id -> value
                    }
                    .toMap
                val values = Validation.complete(descriptor,adapter.filters,Some(preset.id),overrides)
                val initial = MetricRequest(
                  values,
                  Map.empty,
                  1 + random.nextInt(200),
                  descriptor.labels(random.nextInt(descriptor.labels.size))
                    .id,
                  _ => true
                )
                val features = random
                  .shuffle(metric.queryFeatures(queryRepresentation,initial)
                    .features.filter(_.settable))
                val (_,selectedStates) =
                  features.foldLeft((0,Vector.empty[(String,FeatureState.Value)])) {
                    case ((mustCount,selected),feature) =>
                      val state = (Vector(FeatureState.ON) ++ descriptor.featureStates.states)(random.nextInt(
                        descriptor.featureStates.states.size + 1
                      ))
                      if (state == FeatureState.MUST && mustCount >= descriptor.featureStates.maxMust)
                        (mustCount,selected)
                      else
                        (
                          mustCount +
                            (if (state == FeatureState.MUST)
                               1
                             else
                               0),
                          selected :+ (feature.id -> state)
                        )
                  }
                val states = selectedStates.toMap
                val eligible: String => Boolean =
                  id =>
                    id != queryId && adapterById.get(id)
                      .exists(rec => adapter.admits(rec,queryEntry,values))
                compact(queryRepresentation,initial.copy(featureStates = states,eligible = eligible))
                val request = SearchRequest(
                  Validation.Contract,
                  UseCase.withName(adapter.useCase),
                  adapter.patientId(query),
                  Some(descriptor.id),
                  Some(preset.id),
                  overrides,
                  Some(states),
                  Some(initial.minLabel),
                  Some(initial.limit)
                )
                val results = Vector.fill(3)(referenceService.search(request,"laws"))
                if (
                  results.map(_.map(x => Json.stringify(Json.toJson(x))))
                    .distinct
                    .size != 1
                )
                  violations += "law 3: random miss/hit/hit differ"
                results.last
                  .foreach(result =>
                  rowsLaws(referenceService,request,result,descriptor,seed)
                    .foreach(violations += _)
                )
              }
          }
      }
        .failed.foreach(e => violations += s"${descriptor.id}: ${e.getClass.getSimpleName}: ${e.getMessage}")
    } catch {
      // Catch recursive metric extension points so the law check can report their failure.
      case _: StackOverflowError =>
        violations +=
          "score, scan and explain call each other; define score directly (CONTRACT.md, metric recipe)"
    }
    violations.result()
      .distinct
  }
}

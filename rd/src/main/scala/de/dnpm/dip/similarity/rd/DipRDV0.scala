package de.dnpm.dip.similarity.rd


import de.dnpm.dip.rd.model.RDPatientRecord
import de.dnpm.dip.rd.model.Variant
import scala.collection.mutable
import scala.annotation.tailrec
import RDScoringConstants._
import de.dnpm.dip.similarity.core._
import play.api.libs.json._


// Request and candidate state shared by numeric scoring and explanation.
private[rd] final case class RDPass
(
  query: RDRepr,
  request: MetricRequest,
  leaves: IndexedSeq[String],
  symmetric: Boolean,
  queryClosure: Set[String],
  nulls: Vector[Vector[Double]],
  genes: IndexedSeq[RDGenotypeFeature],
  codes: IndexedSeq[Coded],
  cap: Int,
  description: QueryDescription,
  must: Iterable[String],
  matchmaking: Boolean,
  expert: Boolean
)


private[rd] final case class PhenotypeScore
(
  queryDirection: Option[Double],
  candidateDirection: Option[Double],
  score: Option[Double],
  evidence: Option[Double],
  level: PhenotypeLevel.Value
)


private[rd] final case class GeneMatch
(
  gene: String,
  rung: Int,
  biallelicRequired: Boolean,
  compatible: Boolean,
  score: Double
)


private[rd] final case class GenotypeScore
(
  shared: IndexedSeq[String],
  passing: IndexedSeq[GeneMatch],
  score: Option[Double]
)


private[rd] final case class RDCore
(
  candidateLeaves: IndexedSeq[String],
  closure: Set[String],
  candidateDiagnoses: IndexedSeq[Coded],
  genotype: GenotypeScore,
  phenotype: PhenotypeScore,
  status: Option[Coded],
  diagnosisScore: Option[Double],
  clinical: IndexedSeq[ClinicalPart],
  clinicalSimilarity: Option[Double],
  label: String
)


/** Default dip-rd-v0 metric, scoring specification sections 4 and 5.2. */
final class DipRDV0
(
  resources: RDResources
)
extends SimilarityMetric[RDPatientRecord]
{
  type Repr = RDRepr


  type Prepared = RDCohortTerms


  val descriptor: MetricDescriptor = DipRDV0.load().copy(resources = resources.versions)


  private val hpo = resources.hpo


  private val ordering = Extraction.ordering


  private def coded(id: String): Coded =
    Coded(id,hpo.terms(id).label)


  private def genotypeFeatureId(feature: RDGenotypeFeature): String =
    "ge:" + feature.gene + "|" + feature.alleleKey


  private def active(id: String,request: MetricRequest): Boolean =
    !request.featureStates.get(id).contains(FeatureState.IGNORE)


  private def bool(id: String,request: MetricRequest): Boolean =
    request.parameters(id).as[Boolean]


  private def activeQueryLeaves(query: RDRepr,request: MetricRequest): IndexedSeq[String] =
    query
      .leaves
      .map(_.code)
      .filter(id => active("ph:" + id,request))


  def represent(record: RDPatientRecord): RDRepr = {
    val terms = record.hpoTerms.toList.map(_.value.code.value)
    RDRepr(
      hpo.leaves(terms).map(coded),
      Extraction.diagnoses(record),
      Extraction.genotype(record),
      Extraction.ageBand(record),
      Extraction.sex(record),
      terms.filter(id => hpo.replacement(id).isEmpty).distinct.sorted(ordering).toIndexedSeq,
      Some(Extraction.coded(record.patient.gender).display)
    )
  }


  def prepare(cohort: Cohort[RDRepr]): RDCohortTerms =
    RDCohortTerms(
      cohort.members.flatMap(_.leaves.map(_.code)).sorted(ordering)
    )


  def defaultPreset(query: RDRepr): String =
    if (!Extraction.solved(query.diagnoses) && query.genotype.nonEmpty)
      "MATCHMAKING"
    else
      "DIAGNOSE_ME"


  override def defaultFeatureStates(query: RDRepr,preset: String): Map[String,FeatureState.Value] =
    if (preset == "SAME_DIAGNOSIS")
      Extraction
        .diagnosisCodes(query.diagnoses)
        .map(entry => "dx:" + entry.code)
        .sorted(ordering)
        .take(MaxDefaultDiagnosisFeatures)
        .map(_ -> FeatureState.MUST)
        .toMap
    else
      Map.empty


  def queryFeatures(query: RDRepr,request: MetricRequest): QueryDescription = {
    def feature(
      id: String,
      modality: String,
      display: String,
      enabled: Boolean = true,
      group: Option[String] = None
    ): QueryFeature =
      QueryFeature(id,Some(modality),display,group,enabled && active(id,request),true,None)
    val features =
      Extraction
        .diagnosisCodes(query.diagnoses)
        .map(entry => feature("dx:" + entry.code,"diagnosis",entry.display)) ++
        query.leaves.map(entry => feature("ph:" + entry.code,"phenotype",entry.display)) ++
        query
          .genotype
          .map(gene =>
            feature(
              genotypeFeatureId(gene),
              "genotype",
              gene.gene +
                (if (gene.alleleKey == "-")
                   ""
                 else
                   " " + gene.alleleKey),
              group = Some(gene.gene)
            )
          ) ++
        query.ageBand.toIndexedSeq.map(a => feature("clin:age","clinical",a,bool("clinical.age",request))) ++
        query
          .sex
          .toIndexedSeq
          .map(score =>
            feature("clin:sex","clinical",query.sexDisplay.getOrElse(score),bool("clinical.sex",request))
          )
    val unknown = query.unknownTerms.distinct.sorted(ordering)
    val warnings =
      (if (unknown.nonEmpty)
         List(Warning("UNKNOWN_TERMS",RDDisplay.UnknownTerms,unknown.toList))
       else
         Nil) ++
        (if (
           activeQueryLeaves(query,request).nonEmpty &&
           activeQueryLeaves(query,request).size < MinimumInformativeProfileSize
         )
           List(
             Warning(
               "PROFILE_LOW_SPECIFICITY",
               RDDisplay.lowSpecificity(activeQueryLeaves(query,request).size) +
                 (if (
                    features.exists(feature =>
                      feature.modality.contains("phenotype") &&
                        request.featureStates.get(feature.id).contains(FeatureState.IGNORE)
                    )
                  )
                    RDDisplay.MindestensEinBegriffIstAufNichtBerucksichtigt
                  else
                    ""),
               Nil
             )
           )
         else
           Nil)
    val legend =
      if (bool("matchmaking",request) || activeQueryLeaves(query,request).isEmpty)
        RDDisplay.HochKompatiblesGemeinsamesGenUndMindestensMittlere
      else
        RDDisplay.HochStarkePhanotypEvidenzUndKompatiblesGemeinsames
    QueryDescription(features,warnings,Some(legend))
  }


  // Scoring specification 4.2.2: sum each query term's best Resnik IC, divided by query self-information.
  private def direction(queryTerms: IndexedSeq[String],closure: Set[String]): Option[Double] = {
    val denominator = queryTerms.map(id => hpo.terms(id).ic).sum
    if (queryTerms.isEmpty || closure.isEmpty || denominator == 0)
      None
    else
      Some(queryTerms.map { term =>
        val commonAncestor = hpo.ancestorsByIc(term).find(closure).get
        hpo.terms(commonAncestor).ic
      }.sum / denominator)
  }


  private val buckets = NullBucket
    .values
    .toVector
    .map(_.toString.split("-").map(_.toInt))
    .map(bounds => (bounds(0),bounds(1)))
  // Scoring specification 4.2.4: samples per candidate-size bucket.
  private def bucket(size: Int): Int = {
    val index = buckets.indexWhere(_._2 >= size)
    if (index < 0)
      buckets.size - 1
    else
      index
  }

  // Scoring specification 4.2.4: 6 × 2,000 cohort profiles, Park–Miller seed 4242, reproducible per cohort/query.
  // Within a cohort, nulls depend only on active leaves and mode; Prepared caches sorted buckets.
  // The own cohort is the reference population; evidence is not calibrated against an external population.
  private def nullDistribution(
    terms: IndexedSeq[String],
    query: IndexedSeq[String],
    symmetric: Boolean
  ): Vector[Vector[Double]] = {
    if (terms.isEmpty || query.isEmpty)
      Vector.fill(buckets.size)(Vector.empty)
    else {
      // Park–Miller "minimal standard", scoring specification 4.2.4.
      val random = Iterator
        .iterate(NullSeed)(seed => seed * RandomMultiplier % RandomModulus)
        .drop(1)
        .map(_.toDouble / RandomModulus.toDouble)
      val cache = mutable.Map.empty[IndexedSeq[String],Double]
      val queryClosure = hpo.closure(query)
      buckets.map { case (minimumSize,maximumSize) =>
        Vector
          .fill(NullSamples) {
            val size = minimumSize + math.floor(random.next() * (maximumSize - minimumSize + 1).toDouble).toInt
            val leaves = hpo.leaves(
              Vector.fill(size)(terms(math.floor(random.next() * terms.size.toDouble).toInt))
            )
            // A sample without informative terms contributes zero to the empirical null.
            cache.getOrElseUpdate(
              leaves,
              rawScore(query,leaves,symmetric,hpo.closure(leaves),queryClosure)
                .score
                .getOrElse(NoMatchScore)
            )
          }
          .sorted
      }
    }
  }


  private def ref(entry: Coded,prefix: String): FeatureRef =
    FeatureRef(
      Some(prefix + entry.code),
      entry.display,
      Some(entry.code),
      None
    )


  private def explanation(
    matches: IndexedSeq[Match],
    facts: IndexedSeq[Fact],
    notes: IndexedSeq[Note],
    extra: JsObject
  ): Explanation =
    Explanation(matches,facts,notes,Some(extra))


  private def rawScore(
    query: IndexedSeq[String],
    candidate: IndexedSeq[String],
    symmetric: Boolean,
    candidateClosure: Set[String],
    queryClosure: Set[String]
  ): PhenotypeScore = {
    val queryDirection = direction(query,candidateClosure)
    val candidateDirection =
      if (symmetric)
        direction(candidate,queryClosure)
      else
        None
    val score =
      if (symmetric)
        for {
          ab <- queryDirection
          ba <- candidateDirection
        }
          yield (ab + ba) / 2
      else
        queryDirection
    PhenotypeScore(queryDirection,candidateDirection,score,None,PhenotypeLevel.NONE)
  }


  private def phenotype(
    query: IndexedSeq[String],
    candidate: IndexedSeq[String],
    symmetric: Boolean,
    nulls: Vector[Vector[Double]],
    candidateClosure: Set[String],
    queryClosure: Set[String]
  ): PhenotypeScore = {
    val raw = rawScore(query,candidate,symmetric,candidateClosure,queryClosure)
    val samples = nulls(bucket(candidate.size))
    val evidence = raw
      .score
      .filter(_ => samples.nonEmpty)
      .map { score =>
        // Lower bound preserves the inclusive tolerance of specification 4.2.4.
        @tailrec
        def lowerBound(low: Int,high: Int): Int =
          if (low >= high)
            low
          else {
            val middle = low + (high - low) / 2
            if (samples(middle) < score - EvidenceTolerance)
              lowerBound(middle + 1,high)
            else
              lowerBound(low,middle)
          }
        val count = samples.size - lowerBound(0,samples.size)
        -math.log10((count + 1).toDouble / (samples.size + 1).toDouble)
      }
    val level = evidence
      .map(explanationValue =>
        if (explanationValue >= HighEvidence)
          PhenotypeLevel.HIGH
        else if (explanationValue >= MediumEvidence)
          PhenotypeLevel.MEDIUM
        else if (explanationValue >= LowEvidence)
          PhenotypeLevel.LOW
        else
          PhenotypeLevel.NONE
      )
      .getOrElse(PhenotypeLevel.NONE)
    raw.copy(evidence = evidence,level = level)
  }


  private def phenotypeExplanation(
    query: IndexedSeq[String],
    candidate: IndexedSeq[String],
    symmetric: Boolean,
    candidateClosure: Set[String],
    result: PhenotypeScore
  ): Explanation = {
    val PhenotypeScore(queryDirection,candidateDirection,score,evidence,level) = result
    val perTerm = query.map { termMatch =>
      val ancestor = hpo.ancestorsByIc(termMatch).find(candidateClosure)
      val informative = ancestor.filter(id => hpo.terms(id).ic > 0)
      val best = informative.flatMap(u => candidate.filter(id => hpo.ancestors(id)(u)).sorted(ordering).headOption)
      PerQueryTerm(coded(termMatch),best.map(coded),informative.map(coded),ancestor.map(id => hpo.terms(id).ic))
    }
    val paired = perTerm.flatMap(_.bestCandidateTerm.map(_.code)).toSet
    val only = candidate.filterNot(paired).map(coded)
    val detail = RDPhenotypeDetail(
      if (symmetric)
        PhenotypeMode.SYMMETRIC
      else
        PhenotypeMode.ONE_SIDED,
      score,
      queryDirection,
      candidateDirection,
      evidence,
      level,
      if (score.nonEmpty)
        Some(NullBucket.values.toVector(bucket(candidate.size)))
      else
        None,
      perTerm,
      only,
      Vector.empty
    )
    // The row shows every informative shared term; the portal shortens the line.
    val inRow = perTerm
      // the shared term must carry at least half the information of the index term (no near-root ancestors)
      .filter(t => t.bestCandidateTerm.nonEmpty && t.ic.exists(ic => ic > 0 && ic >= 0.5 * hpo.terms(t.queryTerm.code).ic))
      .map(_.queryTerm.code)
      .toSet
    val matches =
      perTerm.map { termMatch =>
        val relation = termMatch
          .ic
          .map { ic =>
            val (code,text,tone) =
              if (ic == 0)
                ("NO_COMMON_TERM",RDDisplay.KeinGemeinsamerOberbegriff,RelationTone.NONE)
              else if (ic < 0.5 * hpo.terms(termMatch.queryTerm.code).ic)
                // a shared ancestor near the root of the ontology is no real evidence; say so and do not mark it as a match
                (
                  "DISTANT_ANCESTOR",
                  RDDisplay.NurEntfernterOberbegriff + termMatch.commonAncestor.get.display,
                  RelationTone.NONE
                )
              else if (termMatch.bestCandidateTerm.exists(_.code == termMatch.queryTerm.code))
                ("SAME_TERM",RDDisplay.GleicherTerm,RelationTone.EXACT)
              else if (termMatch.commonAncestor.exists(_.code == termMatch.queryTerm.code))
                ("CANDIDATE_MORE_SPECIFIC",RDDisplay.CandidateMoreSpecific,RelationTone.PARTIAL)
              else if (termMatch.commonAncestor.map(_.code) == termMatch.bestCandidateTerm.map(_.code))
                ("CANDIDATE_MORE_GENERAL",RDDisplay.CandidateMoreGeneral,RelationTone.PARTIAL)
              else
                (
                  "COMMON_ANCESTOR",
                  RDDisplay.GemeinsamerOberbegriff + termMatch.commonAncestor.get.display,
                  RelationTone.PARTIAL
                )
            Relation(code,text,tone,None)
          }
        Match(
          Some(ref(termMatch.queryTerm,"ph:")),
          termMatch.bestCandidateTerm.map(ref(_,"ph:")),
          relation,
          termMatch.ic,
          inRow(termMatch.queryTerm.code),
          None
        )
      } ++ only.map(entry => Match(None,Some(ref(entry,"ph:")),None,None,false,None))
    val fact = Fact(
      "level",
      RDDisplay.PhanotypUbereinstimmungGegenuberZufall,
      None,
      Some(Coded(level.toString,descriptor.labels.find(_.id == level.toString).get.text)),
      evidence,
      score.nonEmpty,
      false,
      None
    )
    explanation(matches,Vector(fact),Vector.empty,Json.toJsObject(detail))
  }


  private def genotype(
    query: IndexedSeq[RDGenotypeFeature],
    candidate: IndexedSeq[RDGenotypeFeature],
    cap: Int
  ): GenotypeScore = {
    val queryGenes = query.groupBy(_.gene)
    val candidateGenes = candidate.groupBy(_.gene)
    def biallelic(features: IndexedSeq[RDGenotypeFeature]): Boolean = {
      val distinctAlleles = features.map(_.alleleKey).distinct.size
      val biallelicCodes =
        Set(Variant.Zygosity.Homozygous,Variant.Zygosity.Hemi,Variant.Zygosity.CompHet).map(_.toString)
      val recordedZygosities = features.flatMap(_.variants).flatMap(_.zygosity).map(_.code)
      distinctAlleles >= BiallelicAlleleCount || recordedZygosities.exists(biallelicCodes)
    }
    val shared = (queryGenes.keySet intersect candidateGenes.keySet).toIndexedSeq.sorted(ordering)
    val passing =
      shared
        .flatMap { gene =>
          val candidateAlleles = candidateGenes(gene).map(_.alleleKey).toSet
          val sameVariant = queryGenes(gene).exists { feature =>
            feature.alleleKey != "-" && candidateAlleles(feature.alleleKey)
          }
          val rung =
            if (sameVariant)
              SameVariantRung
            else
              SameGeneRung
          val modes = (queryGenes(gene) ++ candidateGenes(gene)).flatMap(_.modes).toSet
          val required =
            modes.nonEmpty &&
              modes.forall(modality => modality == InheritanceMode.AR || modality == InheritanceMode.XLR)
          val compatible = !required || (biallelic(queryGenes(gene)) && biallelic(candidateGenes(gene)))
          if (rung > cap)
            None
          else
            Some(
              GeneMatch(
                gene,
                rung,
                required,
                compatible,
                if (!compatible)
                  IncompatibleGeneScore
                else if (rung == SameVariantRung)
                  SameVariantScore
                else
                  SameGeneScore
              )
            )
        }
        .sortBy(geneMatch => (-geneMatch.score,geneMatch.gene))(
          Ordering.Tuple2(Ordering.Double.TotalOrdering,ordering)
        )
    val best = passing.headOption
    val score =
      if (query.isEmpty || candidate.isEmpty)
        None
      else
        Some(best.map(_.score).getOrElse(NoMatchScore))
    GenotypeScore(shared,passing,score)
  }


  private def genotypeExplanation(
    query: IndexedSeq[RDGenotypeFeature],
    candidate: IndexedSeq[RDGenotypeFeature],
    result: GenotypeScore
  ): Explanation = {
    val GenotypeScore(shared,passing,score) = result
    val queryGenes = query.groupBy(_.gene)
    val candidateGenes = candidate.groupBy(_.gene)
    val best = passing.headOption
    val detail = RDGenotypeDetail(
      best.map(_.gene),
      best.map(_.rung),
      best.map(_.compatible),
      best.map(_.biallelicRequired),
      best.toIndexedSeq.flatMap(termMatch => queryGenes(termMatch.gene).flatMap(_.variants)),
      best.toIndexedSeq.flatMap(termMatch => candidateGenes(termMatch.gene).flatMap(_.variants)),
      shared.filterNot(gene => best.exists(_.gene == gene)),
      (queryGenes.keySet -- candidateGenes.keySet).toIndexedSeq.sorted(ordering),
      (candidateGenes.keySet -- queryGenes.keySet).toIndexedSeq.sorted(ordering)
    )
    def geneRef(gene: String,variants: IndexedSeq[GenotypeVariant]): FeatureRef =
      FeatureRef(
      None,
      gene,
      Some(gene),
      Some(variants.map(_.alleleKey).mkString(", "))
    )
    def plain(gene: String): FeatureRef =
      FeatureRef(None,gene,Some(gene),None)
    val matches =
      best
        .toIndexedSeq
        .map { termMatch =>
          Match(
            Some(geneRef(termMatch.gene,detail.queryVariants)),
            Some(geneRef(termMatch.gene,detail.candidateVariants)),
            Some(
              Relation(
                if (termMatch.rung == SameVariantRung)
                  "SAME_VARIANT"
                else
                  "SAME_GENE",
                if (termMatch.rung == SameVariantRung)
                  RDDisplay.GleicheVariante
                else
                  RDDisplay.GleichesGen,
                if (!termMatch.compatible)
                  RelationTone.CONFLICT
                else if (termMatch.rung == SameVariantRung)
                  RelationTone.EXACT
                else
                  RelationTone.PARTIAL,
                Some(termMatch.rung)
              )
            ),
            Some(termMatch.score),
            true,
            None
          )
        } ++
        detail
          .otherSharedGenes
          .map(gene =>
            Match(
              Some(plain(gene)),
              Some(plain(gene)),
              Some(Relation("OTHER_SHARED_GENE",RDDisplay.WeiteresGemeinsamesGen,RelationTone.PARTIAL,None)),
              None,
              false,
              None
            )
          ) ++ detail.queryOnlyGenes.map(gene => Match(Some(plain(gene)),None,None,None,false,None)) ++
        detail.candidateOnlyGenes.map(gene => Match(None,Some(plain(gene)),None,None,false,None))
    val notes =
      (
        if (score.contains(NoMatchScore))
          Vector(
            Note(
              "NO_PASSING_GENE",
              RDDisplay.KeinGemeinsamesGenInnerhalbDerGewahltenUbereinstimmungsstufe,
              NoteTone.INFO,
              false,
              None
            )
          )
        else
          Vector.empty
      ) ++
        (
          if (best.exists(_.biallelicRequired))
            Vector(
              Note(
                "BIALLELIC_REQUIRED",
                RDDisplay.ErbgangAutosomalRezessivOderXChromosomalBiallelischer,
                NoteTone.INFO,
                false,
                None
              )
            )
          else
            Vector.empty
        ) ++
        (
          if (best.exists(termMatch => !termMatch.compatible))
            Vector(
              Note(
                "INHERITANCE_INCOMPATIBLE",
                RDDisplay.ErbgangNichtVereinbarBiallelischerStatusNichtAuf,
                NoteTone.CONFLICT,
                false,
                None
              )
            )
          else
            Vector.empty
        )
    explanation(matches,Vector.empty,notes,Json.toJsObject(detail))
  }


  private def diagnosis(query: IndexedSeq[Coded],candidate: IndexedSeq[Coded]): Option[Double] = {
    Option.when(query.nonEmpty && candidate.nonEmpty)(
      if (query.exists(entry => candidate.exists(_.code == entry.code)))
        FullMatchScore
      else
        NoMatchScore
    )
  }


  private def diagnosisExplanation(
    query: IndexedSeq[Coded],
    candidate: IndexedSeq[Coded],
    status: Option[Coded]
  ): Explanation = {
    val shared = query.filter(entry => candidate.exists(_.code == entry.code))
    val matches =
      shared.map { entry =>
        Match(
          Some(ref(entry,"dx:")),
          candidate.find(_.code == entry.code).map(ref(_,"dx:")),
          Some(Relation("SAME_DIAGNOSIS",RDDisplay.GleicheDiagnose,RelationTone.EXACT,None)),
          None,
          false,
          None
        )
      } ++
        query
          .filterNot(entry => shared.exists(_.code == entry.code))
          .map(entry => Match(Some(ref(entry,"dx:")),None,None,None,false,None)) ++
        candidate
          .filterNot(entry => shared.exists(_.code == entry.code))
          .map(entry => Match(None,Some(ref(entry,"dx:")),None,None,false,None))
    val fact = Fact("verificationStatus",RDDisplay.VerificationStatus,None,status,None,false,false,None)
    explanation(
      matches,
      Vector(fact),
      Vector.empty,
      Json.toJsObject(RDDiagnosisDetail(query,candidate,shared,status))
    )
  }


  private def clinical(query: RDRepr,candidate: RDRepr,request: MetricRequest): IndexedSeq[ClinicalPart] = {
    Vector(
      (ClinicalKey.age,query.ageBand,candidate.ageBand),
      (ClinicalKey.sex,query.sex,candidate.sex)
    ).map { case (key,a,b) =>
      val used =
        bool("clinical." + key.toString,request) && active("clin:" + key.toString,request) && a.nonEmpty &&
          b.nonEmpty
      val score =
        if (!used)
          None
        else
          Some(
            if (key == ClinicalKey.sex) {
              if (a == b)
                FullMatchScore
              else
                NoMatchScore
            } else {
              val bands = AgeBand.values.toVector.map(_.toString)
              math.abs(bands.indexOf(a.get) - bands.indexOf(b.get)) match {
                case 0 =>
                  FullMatchScore
                case 1 =>
                  AdjacentAgeScore
                case _ =>
                  NoMatchScore
              }
            }
          )
      ClinicalPart(
        key,
        a.map(v =>
          Coded(
            v,
            if (key == ClinicalKey.sex)
              query.sexDisplay.getOrElse(v)
            else
              v
          )
        ),
        b.map(v =>
          Coded(
            v,
            if (key == ClinicalKey.sex)
              candidate.sexDisplay.getOrElse(v)
            else
              v
          )
        ),
        score,
        used
      )
    }
  }


  /** Applies the selected measure to a set criterion; STANDARD and missing scores pass through. */
  private def measured(
    standard: Option[Double],
    overlap: => Double,
    querySize: => Int,
    candidateSize: => Int,
    request: MetricRequest,
    // The standard score already is a symmetric best-match average (Chamfer in similarity space).
    bestMatch: Boolean = false
  ): Option[Double] = {
    val measure = Measure.of(request.parameters)
    if (measure == Measure.STANDARD || (bestMatch && measure == Measure.CHAMFER))
      standard
    else
      standard.flatMap(value =>
        Measure.overlap(measure,overlap,querySize.toDouble,candidateSize.toDouble,value)
          .orElse(Some(value))
      )
  }


  /** Ancestor-propagated HPO terms with positive information content (drops root-level terms). */
  private def informative(closure: Set[String]): Set[String] =
    closure.filter(id => hpo.terms.get(id).exists(_.ic > 0))


  private def clinicalScore(parts: IndexedSeq[ClinicalPart]): Option[Double] = {
    val scores = parts.flatMap(_.score)
    if (scores.isEmpty)
      None
    else
      Some(scores.sum / scores.size.toDouble)
  }


  private def clinicalExplanation(parts: IndexedSeq[ClinicalPart]): Explanation = {
    val facts = parts.map(candidate =>
      Fact(
        candidate.key.toString,
        if (candidate.key == ClinicalKey.age)
          RDDisplay.OnsetAge
        else
          RDDisplay.Geschlecht,
        candidate.query,
        candidate.candidate,
        candidate.score,
        candidate.used,
        false,
        None
      )
    )
    explanation(Vector.empty,facts,Vector.empty,Json.toJsObject(RDClinicalDetail(parts)))
  }


  private def pass(prepared: RDCohortTerms,query: RDRepr,request: MetricRequest): RDPass = {
    val leaves = activeQueryLeaves(query,request)
    val symmetric = request.parameters("phenotype.mode").as[PhenotypeMode.Value] == PhenotypeMode.SYMMETRIC
    val queryClosure = hpo.closure(leaves)
    val nulls =
      prepared.nullDistribution(leaves,symmetric) {
        nullDistribution(prepared.terms,leaves,symmetric)
      }
    val genes = query.genotype.filter(feature => active(genotypeFeatureId(feature),request))
    val codes = Extraction.diagnosisCodes(query.diagnoses).filter(entry => active("dx:" + entry.code,request))
    val cap = request.parameters("genotype.maxRung").as[Int]
    val description = queryFeatures(query,request)
    val known = description.features.filter(_.active).map(_.id).toSet
    val must = request
      .featureStates
      .collect {
        case (id,FeatureState.MUST) if known(id) =>
          id
      }
    RDPass(
      query,
      request,
      leaves,
      symmetric,
      queryClosure,
      nulls,
      genes,
      codes,
      cap,
      description,
      must,
      bool("matchmaking",request),
      bool("allModalitiesMustMatch",request)
    )
  }


  private def core(pass: RDPass,id: String,candidate: RDRepr): Option[RDCore] = {
    val query = pass.query
    val request = pass.request
    val genes = pass.genes
    val cap = pass.cap
    if (!request.eligible(id))
      None
    else {
      val candidateLeaves = candidate.leaves.map(_.code)
      val closure = hpo.closure(candidateLeaves)
      val candidateDiagnoses = Extraction.diagnosisCodes(candidate.diagnoses)
      val mustOk = pass
        .must
        .forall { id =>
          if (id.startsWith("ph:"))
            closure(id.stripPrefix("ph:"))
          else if (id.startsWith("dx:"))
            candidateDiagnoses.exists(_.code == id.stripPrefix("dx:"))
          else if (id.startsWith("ge:"))
            genes
              .find(genotypeFeatureId(_) == id)
              .exists(feature =>
                candidate
                  .genotype
                  .exists(gene =>
                    gene.gene == feature.gene &&
                      (cap == SameGeneRung || (feature.alleleKey != "-" && feature.alleleKey == gene.alleleKey))
                  )
              )
          else if (id == "clin:age")
            query.ageBand.nonEmpty && query.ageBand == candidate.ageBand
          else if (id == "clin:sex")
            query.sex.nonEmpty && query.sex == candidate.sex
          else
            true
        }
      if (!mustOk)
        None
      else {
        val genotypeScore = genotype(genes,candidate.genotype,cap)
        val shared = genotypeScore.passing.nonEmpty
        if (pass.matchmaking && genes.nonEmpty && !shared)
          None
        else {
          val phenotypeScore = phenotype(
            pass.leaves,
            candidateLeaves,
            pass.symmetric,
            pass.nulls,
            closure,
            pass.queryClosure
          )
          val status = Extraction.mainStatus(candidate.diagnoses)
          val diagnosisScore = diagnosis(pass.codes,candidateDiagnoses)
          val parts = clinical(query,candidate,request)
          val clinicalSimilarity = clinicalScore(parts)
          val scores = Vector(
            ("diagnosis",diagnosisScore,diagnosisScore.nonEmpty),
            ("phenotype",phenotypeScore.score,phenotypeScore.score.nonEmpty),
            ("genotype",genotypeScore.score,genotypeScore.score.nonEmpty),
            ("clinical",clinicalSimilarity,clinicalSimilarity.nonEmpty)
          )
          if (pass.expert && !ExpertFilter.acceptsScores(scores,request.parameters))
            None
          else
            Some(
              RDCore(
                candidateLeaves,
                closure,
                candidateDiagnoses,
                genotypeScore.copy(score = measured(
                  genotypeScore.score,
                  genotypeScore.passing.map(_.score).sum,
                  genes.map(_.gene).distinct.size,
                  candidate.genotype.map(_.gene).distinct.size,
                  request
                )),
                phenotypeScore.copy(score = measured(
                  phenotypeScore.score,
                  informative(closure).intersect(informative(pass.queryClosure)).size.toDouble,
                  informative(pass.queryClosure).size,
                  informative(closure).size,
                  request,
                  bestMatch = true
                )),
                status,
                measured(
                  diagnosisScore,
                  pass.codes.map(_.code).toSet.intersect(candidateDiagnoses.map(_.code).toSet).size.toDouble,
                  pass.codes.map(_.code).distinct.size,
                  candidateDiagnoses.map(_.code).distinct.size,
                  request
                ),
                parts,
                clinicalSimilarity,
                // Labels use the standard scores computed above, whatever the measure.
                LabelRules.label(
                  phenotypeScore.level,
                  shared,
                  genotypeScore.score.exists(_ >= SameGeneScore),
                  pass.matchmaking,
                  pass.leaves.isEmpty
                )
              )
            )
        }
      }
    }
  }


  private def labelReason(
    label: String,
    level: PhenotypeLevel.Value,
    geneFirst: Boolean,
    genotypeExplanation: Explanation,
    phenotypeExplanation: Explanation
  ): Explanation = {
    val gene = (genotypeExplanation.extra.get \ "gene").asOpt[String]
    val evidence =
      RDDisplay.PhanotypEvidenz +
        Map(
          "HIGH" -> RDDisplay.Stark,
          "MEDIUM" -> RDDisplay.Mittel,
          "LOW" -> RDDisplay.Schwach,
          "NONE" -> RDDisplay.Keine
        )(level.toString)
    def geneFinding: String =
      RDDisplay.GemeinsamesGen + gene.get + " (" +
        (if ((genotypeExplanation.extra.get \ "rung").asOpt[Int].contains(SameVariantRung))
           RDDisplay.GleicheVariante
         else
           RDDisplay.GleichesGen) +
        (if ((genotypeExplanation.extra.get \ "compatible").asOpt[Boolean].contains(false))
           RDDisplay.ErbgangNichtVereinbar
         else
           "") + ")"
    def phenotypeFinding: String =
      evidence +
        phenotypeExplanation
          .matches
          .find(termMatch => termMatch.query.nonEmpty && termMatch.candidate.nonEmpty)
          .fold("") { termMatch =>
            s" (${termMatch.query.get.display} – ${termMatch.candidate.get.display}; ${termMatch
                .relation
                .get
                .text})"
          }
    val finding =
      label match {
        case "NONE" =>
          RDDisplay.KeineRegelErfullt
        case _ if geneFirst =>
          geneFinding + "; " + evidence
        case "HIGH" =>
          geneFinding + "; " + evidence
        case "MEDIUM" if Set("HIGH","MEDIUM")(level.toString) && gene.nonEmpty =>
          geneFinding + "; " + evidence
        case "MEDIUM" =>
          phenotypeFinding
        case "LOW" if level != PhenotypeLevel.NONE =>
          phenotypeFinding
        case _ =>
          geneFinding + "; " + evidence
      }
    val text = finding.head.toUpper.toString + finding.tail
    // Label tones cannot be encoded by NoteTone without a schema change.
    Explanation(Vector.empty,Vector.empty,Vector(Note("LABEL_REASON",text,NoteTone.INFO,true,None)),None)
  }


  private def explained(pass: RDPass,id: String,candidate: RDRepr,entry: RDCore): CandidateScore = {
    val description = pass.description
    val leaves = pass.leaves
    val candidateLeaves = entry.candidateLeaves
    val diagnosisScore = entry.diagnosisScore
    val phenotypeScore = entry.phenotype.score
    val genotypeScore = entry.genotype.score
    val clinicalSimilarity = entry.clinicalSimilarity
    val diagnosisDetailExplanation = diagnosisExplanation(pass.codes,entry.candidateDiagnoses,entry.status)
    val phenotypeDetailExplanation = phenotypeExplanation(
      leaves,
      candidateLeaves,
      pass.symmetric,
      entry.closure,
      entry.phenotype
    )
    val genotypeDetailExplanation = genotypeExplanation(pass.genes,candidate.genotype,entry.genotype)
    val clinicalDetailExplanation = clinicalExplanation(entry.clinical)
    val modalities = Vector(
      ("diagnosis",diagnosisScore,diagnosisDetailExplanation),
      ("phenotype",phenotypeScore,phenotypeDetailExplanation),
      ("genotype",genotypeScore,genotypeDetailExplanation),
      ("clinical",clinicalSimilarity,clinicalDetailExplanation)
    ).zipWithIndex
      .map { case ((modality,score,explanationValue),index) =>
        val features = description.features.filter(_.modality.contains(modality))
        val note =
          if (score.nonEmpty)
            None
          else {
            val (code,text) =
              if (features.isEmpty)
                (
                  "NO_QUERY_DATA",
                  if (
                    modality == "diagnosis" && pass.query.diagnoses.nonEmpty &&
                    !Extraction.solved(pass.query.diagnoses)
                  )
                    RDDisplay.DieDiagnoseDesIndexpatientenIstNichtGesichert
                  else
                    RDDisplay.NoQueryData
                )
              else if (!features.exists(_.active))
                ("ALL_IGNORED",RDDisplay.AlleMerkmaleDesIndexpatientenInDieserModalitat)
              else if (modality == "phenotype" && leaves.nonEmpty && candidateLeaves.nonEmpty)
                ("UNINFORMATIVE_TERMS",RDDisplay.NurTermeOhneInformationsgehaltKeinVergleichMoglich)
              else
                ("NO_CANDIDATE_DATA",RDDisplay.NoCandidateData)
            Some(Note(code,text,NoteTone.INFO,false,None))
          }
        ModalityScore(
          modality,
          score,
          score.nonEmpty,
          index,
          explanationValue.copy(notes = note.toIndexedSeq ++ explanationValue.notes)
        )
      }
    CandidateScore(
      id,
      entry.label,
      modalities,
      None,
      Some(
        labelReason(
          entry.label,
          entry.phenotype.level,
          pass.matchmaking || leaves.isEmpty,
          genotypeDetailExplanation,
          phenotypeDetailExplanation
        )
      )
    )
  }


  private def explainPositions(
    cohort: Cohort[RDRepr],
    pass: RDPass,
    positions: IndexedSeq[Int]
  ): IndexedSeq[CandidateScore] =
    positions.map { position =>
    if (position < 0 || position >= cohort.ids.size)
      throw new IllegalStateException(s"${descriptor.id}: position $position outside the cohort")
    val id = cohort.ids(position)
    val candidate = cohort.members(position)
    val entry = core(pass,id,candidate).getOrElse(
      throw new IllegalStateException(s"${descriptor.id}: no candidate at position $position")
    )
    explained(pass,id,candidate,entry)
  }


  def score(
    cohort: Cohort[RDRepr],
    prepared: RDCohortTerms,
    query: RDRepr,
    request: MetricRequest
  ): Either[SimilarityError,MetricResult] = {
    val scoringPass = pass(prepared,query,request)
    val candidates = cohort
      .ids
      .zip(cohort.members)
      .flatMap { case (id,candidate) =>
        core(scoringPass,id,candidate).map(entry => explained(scoringPass,id,candidate,entry))
      }
    Right(MetricResult(candidates,Nil))
  }


  override def scan(
    cohort: Cohort[RDRepr],
    prepared: RDCohortTerms,
    query: RDRepr,
    request: MetricRequest
  ): Either[SimilarityError,Scan] = {
    val scoringPass = pass(prepared,query,request)
    val builder = ScoreTable.builder(descriptor,cohort)
    cohort
      .ids
      .indices
      .foreach { position =>
        core(scoringPass,cohort.ids(position),cohort.members(position)).foreach { entry =>
          val scores = Vector(
            entry.diagnosisScore,
            entry.phenotype.score,
            entry.genotype.score,
            entry.clinicalSimilarity
          )
          builder.add(position,entry.label,scores,scores.map(_.nonEmpty),None)
        }
      }
    Right(new Scan(builder.result(),Nil,positions => explainPositions(cohort,scoringPass,positions)))
  }


  /** Positions must belong to this request's scan; invalid or filtered positions throw IllegalStateException. */
  override def explain(
    cohort: Cohort[RDRepr],
    prepared: RDCohortTerms,
    query: RDRepr,
    request: MetricRequest,
    positions: IndexedSeq[Int]
  ): Either[SimilarityError,IndexedSeq[CandidateScore]] =
    Right(
    explainPositions(cohort,pass(prepared,query,request),positions)
  )
}


private[rd] object ExpertFilter
{
  private val threshold = RDScoringConstants.ExpertThreshold


  def acceptsScores(scores: IndexedSeq[(String,Option[Double],Boolean)],values: Map[String,JsValue]): Boolean =
    scores.forall { case (modality,score,assessable) =>
      values("weight." + modality).as[Int] < RDScoringConstants.ExpertWeightStep ||
      (assessable && score.exists(_ >= threshold))
    }
}


object DipRDV0
{
  def load(): MetricDescriptor = {
    val in = getClass.getResourceAsStream("/de/dnpm/dip/similarity/rd/descriptor.json")
    require(in != null,"Missing RD descriptor")
    try Json.parse(in).as[MetricDescriptor]
    finally in.close()
  }
}

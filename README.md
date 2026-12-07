# Similarity

This Scala library searches a site's local patient records using build-time pluggable
metrics. The engine validates requests, scores immutable cohorts, aggregates and sorts
compact results, and supplies explanations on demand. Transport JSON uses contract `v0.3`.

| Module | Responsibility and allowed dependencies |
| --- | --- |
| `core` | Metric API, descriptors, transport, engine and executable laws; Play JSON only. |
| `dip` | Pull-diff index, service, executor and audit; `core` and service-base. |
| [mtb](mtb/README.md) | MTB adapter, default metric and resources; `core` and MTB DTO model. |
| [rd](rd/README.md) | RD adapter, default metric and resources; `core` and RD DTO model. |
| `toys` | Unpublished test sources; `core`, `mtb`, `rd` and their test models/resources. |

The clinical modules do not depend on `dip` or one another; generators/catalogues support tests.
Query services wire `IndexedSimilarityService` to their
adapter and `SimilarityEngine.load`; pass the plain service-base `LocalDB`.
Every snapshot queries all current records under one lock, compares timestamps for
inequality, re-extracts changed records and removes missing ones. Writes through any
path are reflected by the next snapshot. The database must keep its records in memory
(both upstream implementations do); the first search after a change pays the extraction cost.
Pass the service's environment factory and audit directory; its index starts eagerly when enabled (HTTP 503 until ready).

Enable routes at the site with JVM properties (replace `mtb` with `rd` as needed):

```text
-Ddnpm.dip.similarity.enabled=true
-Ddnpm.dip.similarity.mtb.metrics=dip-mtb-v0
-Ddnpm.dip.similarity.mtb.metric.default=dip-mtb-v0
-Ddnpm.dip.similarity.cache.results=32
```

The flag defaults to false. `.<uc>.metrics` selects comma-separated ids, defaulting
to all providers. With exactly one selected metric, it is the default when
`.<uc>.metric.default` is unset. With several, that property is required; start-up
fails with a message naming it. An explicit default must be selected.
The shared LRU is bounded by table count, not bytes; zero disables result caching.
Only the latest prepared cohort per metric is retained. Cache hits still do work
proportional to the cohort size. Metrics and their resources must be on the runtime
classpath through build dependencies; there is no runtime extension directory.

To add a metric, package a descriptor, implement `SimilarityMetric` (or `Unprepared`),
register a public no-argument provider, and run the laws in its own tests. This small
MTB example compares ids only to illustrate the API; replace its representation
and scoring with domain rules. Save the JSON as `/example.json` in your jar:

```json
{"id":"example","version":"1","label":"Beispiel","description":"Beispielmetrik",
 "exhaustive":true,"modalities":[],"modalityScale":{"kind":"UNIT_INTERVAL","text":null},
 "parameters":[],"constraints":[],
 "presets":[{"id":"STANDARD","label":"Standard","sortMode":"SCORE","values":{},"hasDefaultFeatureStates":false}],
 "labels":[{"id":"SCORED","rank":1,"text":"Bewertet","symbol":"","tone":"HIGH"}],
 "hitMinRank":1,"defaultMinLabel":"SCORED",
 "aggregation":{"kind":"METRIC_TOTAL","stepWeights":null,"poolListSize":null,"localRerankBlockedBy":[]},
 "featureStates":{"states":[],"maxMust":0},"resources":{}}
```

```scala
package example
import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.similarity.core._
import play.api.libs.json.Json
class ExampleMetric extends Unprepared[MTBPatientRecord] {
  type Repr = String
  val descriptor = {
    val in = getClass.getResourceAsStream("/example.json")
    try Json.parse(in).as[MetricDescriptor] finally in.close()
  }
  def represent(record: MTBPatientRecord): Repr = record.patient.id.value
  def defaultPreset(query: Repr): String = "STANDARD"
  def queryFeatures(query: Repr, request: MetricRequest): QueryDescription =
    QueryDescription(Vector.empty, Nil, None)
  def score(c: Cohort[Repr], p: Unit, q: Repr, r: MetricRequest) =
    Right(MetricResult(c.ids.zip(c.members).collect {
      case (id, value) if r.eligible(id) =>
        CandidateScore(id, "SCORED", Vector.empty, Some(if (value == q) 1.0 else 0.0), None)
    }, Nil))
}
class ExampleProvider extends SimilarityMetricProvider[MTBPatientRecord] {
  val useCase = "MTB"
  val metrics = Seq(new ExampleMetric)
}
// In the metric's tests, with representative records and an MTBAdapter:
assert(MetricLaws.check(adapter, new ExampleMetric, records, seed = 7L).isEmpty)
```

Put `example.ExampleProvider` on its own line in
`src/main/resources/META-INF/services/de.dnpm.dip.similarity.core.SimilarityMetricProvider`.
Add the jar to the query-service build and select `example` in both metric properties.
Implement `score` directly; `scan` and `explain` have defaults. Representations and
prepared state must be immutable, deterministic and safe for concurrent searches.
An exhaustive metric scores every eligible candidate; custom aggregation kinds also
need a client registry implementation, including reranking if they return a pool.

Each enabled index-patient, search or explanation call appends one audit JSON line;
config reads and disabled calls are not audited. The site passes a directory derived
from `dnpm.dip.data.dir`: `<data.dir>/similarity/audit/{mtb,rd}/`.
It contains owner-only `audit.key` and UTC `audit-YYYY-MM-DD.jsonl` files, with no
automatic retention/deletion. Back up the key with the files. Lines contain, in order,
`ts`, `user`, `useCase`, `action` (`INDEX_PATIENT`, `SEARCH`, `EXPLAIN`), `metric`,
`patientId`, `outcome`, `requestHmac`, `candidateHmac`, `resultCount`, `prevHash`.
The index patient id is plain; request content and candidate ids are HMAC-SHA256
digests (candidate only for explanations). Unavailable digests/counts are null.
Writes use DSYNC; failures fall back to error logging with null digests and retry on
the next call. The plain SHA-256 chain detects middle changes against retained links;
it cannot establish authenticity or detect a rewritten history or truncated tail.
To check links across daily files in filename order, run in the audit directory:

```sh
python3 - <<'PY'
import glob, hashlib, json
previous = '0' * 64
for path in sorted(glob.glob('audit-*.jsonl')):
    for line in open(path, 'rb'):
        raw = line.rstrip(b'\n')
        assert json.loads(raw)['prevHash'] == previous, path
        previous = hashlib.sha256(raw).hexdigest()
PY
```

Run `sbt -batch clean test`. For 200 generated records instead of 50, use
`JAVA_TOOL_OPTIONS=-Ddnpm.dip.similarity.tests.deep=true sbt -batch test`.
Also pass `-Ddnpm.dip.similarity.laws.rows=all` through that variable to check every visible explanation; otherwise
the laws sample boundary and seeded interior rows. Legacy aliases remain accepted:
`similarity.tests.deep` and `similarity.laws.rows`.

## License

MIT, copyright Eberhard Karls Universität Tübingen; see [LICENSE](LICENSE).

"""Contract resource hpo-table v0 (Scoring-Spec-v0 section 4.2.1) from public hp.json + phenotype.hpoa.
Run: python3 -I rd/tools/build_hpo_table.py INPUT_DIRECTORY

Pinned inputs (local files only; this builder never downloads):
hp.json: http://purl.obolibrary.org/obo/hp/releases/2026-09-01/hp.json
SHA-256: a7b3a012e7b4007a35a7cf8da35f2373b54cc16907f80d13d62470d31f833501
phenotype.hpoa: https://github.com/obophenotype/human-phenotype-ontology/releases/download/v2026-09-01/phenotype.hpoa
Annotation header version: 2026-09-02 (HPO release 2026-09-01).
SHA-256: e89aa39c8f97bf5a52c5d160f9250a603681d630ade8ec2679d84ac5aece1f72
"""
import json, math, sys, os
from collections import defaultdict
from hashlib import sha256
raw = sys.argv[1]
out = os.path.join(os.path.dirname(__file__), "..", "src", "main", "resources",
                   "de", "dnpm", "dip", "similarity", "rd", "hpo-table.tsv")
for name, digest in (
    ("hp.json", "a7b3a012e7b4007a35a7cf8da35f2373b54cc16907f80d13d62470d31f833501"),
    ("phenotype.hpoa", "e89aa39c8f97bf5a52c5d160f9250a603681d630ade8ec2679d84ac5aece1f72"),
):
    with open(os.path.join(raw, name), "rb") as source:
        if sha256(source.read()).hexdigest() != digest:
            raise SystemExit(f"SHA-256 mismatch: {name}")
g = json.load(open(os.path.join(raw, "hp.json")))["graphs"][0]
ver = g.get("meta", {}).get("version", "?").rsplit("/", 2)[-2]
cur = lambda u: u.rsplit("/", 1)[-1].replace("_", ":")
label, parents = {}, defaultdict(list)
replacement_targets, alias_owners, obsolete = defaultdict(set), defaultdict(set), {}
for n in g["nodes"]:
    i = cur(n["id"])
    if not i.startswith("HP:") or "lbl" not in n:
        continue
    meta = n.get("meta", {})
    if meta.get("deprecated"):
        obsolete[i] = n["lbl"]
    else:
        label[i] = n["lbl"]
    for prop in meta.get("basicPropertyValues", []):
        if prop["pred"].endswith("/IAO_0100001"):
            replacement_targets[i].add(cur(prop["val"]))
        elif prop["pred"].endswith("#hasAlternativeId"):
            alias_owners[cur(prop["val"])].add(i)
aliases, replacements = {}, {}
for i, owners in alias_owners.items():
    if len(owners) != 1:
        raise SystemExit(f"Alternative id {i} has several owners: {', '.join(sorted(owners))}")
    owner = next(iter(owners))
    if owner not in label:
        raise SystemExit(f"Alternative id {i} has non-current owner: {owner}")
    aliases[i] = owner
for i, targets in replacement_targets.items():
    if i in aliases:
        replacements[i] = aliases[i]
    elif len(targets) != 1 or not targets <= label.keys():
        raise SystemExit(f"Invalid replaced_by targets for {i}: {', '.join(sorted(targets))}")
    else:
        replacements[i] = next(iter(targets))
for e in g["edges"]:
    if e["pred"] == "is_a":
        c, p = cur(e["sub"]), cur(e["obj"])
        if c in label and p in label: parents[c].append(p)
anc = {}
def A(t):
    if t not in anc:
        s = {t}
        for p in parents.get(t, []): s |= A(p)
        anc[t] = s
    return anc[t]
dis, hpoa_date = defaultdict(set), "?"
for line in open(os.path.join(raw, "phenotype.hpoa")):
    if line.startswith("#"):
        if line.lower().startswith("#version") or line.lower().startswith("#date"): hpoa_date = line.strip().split(":", 1)[-1].strip()
        continue
    f = line.rstrip("\n").split("\t")
    if f[0] == "database_id" or f[2] == "NOT" or f[10] != "P" or f[3] not in label: continue
    dis[f[0]].add(f[3])
N = len(dis); cnt = defaultdict(int)
for ts in dis.values():
    for t in set().union(*(A(x) for x in ts)): cnt[t] += 1
with open(out, "w") as o:
    o.write(f"# hpo-table v0\thpo={ver}\tphenotype.hpoa={hpoa_date}\tN={N}\tIC=-ln(n_t/N), n_t=0 -> ln(N)\n# id\tparents\tic\tlabel\treplaced_by\n")
    for t in sorted(label.keys() | replacements.keys() | aliases.keys()):
        if t in label:
            ic = -math.log(cnt[t] / N) if cnt[t] else math.log(N)
            o.write(f"{t}\t{';'.join(sorted(parents.get(t, [])))}\t{ic:.6f}\t{label[t]}\t\n")
        else:
            # Alternative-id ownership identifies the primary even when old
            # replacement metadata lists more than one target.
            target = aliases.get(t, replacements.get(t, ""))
            name = obsolete.get(t, f"Alternative id for {target}")
            o.write(f"{t}\t\t0.000000\t{name}\t{target}\n")
print(len(label), "current terms", len(obsolete), "obsolete terms", len(aliases), "alternative ids", "N", N, ver, hpoa_date)

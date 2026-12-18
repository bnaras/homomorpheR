"""Acceptance test for the R-side parity fixture export.

Proves the fixtures load from Python with the values R wrote --
exactly-round-tripped for the 17-digit CSV numerics, and with the
FORCED categorical ordering that determines site order (and therefore
which site is the lead decryptor). Reference values were printed from
R independently. The expression matrix is not a fixture: each language
reads it from the GEO deposit and verifies the checksum the manifest
declares.

Run: uv run --with numpy --with pandas python verify_fixtures.py <dir>
"""

import hashlib
import json
import sys
from pathlib import Path

import numpy as np
import pandas as pd

D = Path(sys.argv[1] if len(sys.argv) > 1 else ".")
man = json.loads((D / "manifest.json").read_text())
entries = {f["file"]: f for f in man["files"]}
fails = []


def check(label, ok, detail=""):
    print(f"  {'PASS' if ok else 'FAIL'}  {label}{'  ' + detail if detail else ''}")
    if not ok:
        fails.append(label)


print(f"manifest schema v{man['schema_version']} | homomorpheR "
      f"{man['homomorpheR']} | openfhe.R {man['openfhe_R']} | R {man['R_version']}")

print("\n[1] integrity: every declared file present with matching sha256")
for name, e in entries.items():
    p = D / name
    if not p.exists():
        check(name, False, "MISSING")
        continue
    got = hashlib.sha256(p.read_bytes()).hexdigest()
    check(name, got == e["sha256"] and p.stat().st_size == e["bytes"],
          f"{e['bytes']}B")

if fails:
    # Stop here: every downstream check reads these bytes, so continuing
    # would either crash on malformed data or report confusing cascades.
    print(f"\nINTEGRITY FAILURE ({len(fails)}): {fails}")
    print("Fixtures are stale or corrupt. Regenerate with "
          "data-raw/sync_fixtures.sh")
    sys.exit(1)

print("\n[2] OTTA_gex: declared, not exported")
# The matrix is read from the GEO deposit in each language. Its values
# are checked where it is loaded: by otta_gex() in R and by
# load_otta_gex() and tests/test_fixtures.py in homomorphepy.
e = man.get("otta_gex", {})
nrow, ncol = e.get("shape", (0, 0))
check("shape declared", (nrow, ncol) == (3769, 513), f"{nrow}x{ncol}")
check("sha256 of values and names declared",
      len(e.get("sha256", "")) == 64
      and set(e.get("sha256", "")) <= set("0123456789abcdef"))
check("the matrix itself is not among the files",
      not any(name.startswith("otta_gex") for name in entries))

print("\n[3] OTTA clinical: forced dtypes, no inference")
ce = entries["otta_clinical.csv"]
raw = pd.read_csv(D / "otta_clinical.csv", dtype=str)
df = pd.DataFrame(index=raw.index)
for col, spec in ce["dtypes"].items():
    if isinstance(spec, dict) and spec["dtype"] == "category":
        df[col] = pd.Categorical(raw[col], categories=spec["categories"],
                                 ordered=spec["ordered"])
    elif spec == "int64":
        df[col] = raw[col].astype("int64")
    elif spec == "float64":
        df[col] = raw[col].astype("float64")
    else:
        df[col] = raw[col]

check("shape", df.shape == (ce["nrow"], ce["ncol"]), str(df.shape))
check("time[0:3] exact float64",
      list(df["time"][:3]) == [3650.0, 2030.0, 977.0],
      str(list(df["time"][:3])))
check("signature[0:2] exact float64",
      list(df["signature"][:2]) == [-0.064492088000000003,
                                    -0.042966967000000002],
      str(list(df["signature"][:2])))
check("status is int64 with 2475 deaths",
      df["status"].dtype == "int64" and int(df["status"].sum()) == 2475)

print("\n[4] site order is FORCED from the manifest (protocol semantics)")
site_col = ce["site_column"]
cats = list(df[site_col].cat.categories)
R_LEVELS = ["AOC", "AOV", "BRO", "CNI", "DOV", "GER", "HAW", "LAX", "MAY",
            "NCO", "POC", "POL", "RTR", "SEA", "SRF", "TRI", "UKO", "USC",
            "VAN", "WMH"]
check("categories == R level order", cats == R_LEVELS, str(cats))
check("manifest site_order == R level order", ce["site_order"] == R_LEVELS)
sizes = {k: int(v) for k, v in ce["site_sizes"].items()}
observed = {c: int((df[site_col] == c).sum()) for c in cats}
check("site sizes match manifest", observed == sizes, str(observed))
check("smallest and largest site", min(sizes.values()) == 11
      and max(sizes.values()) == 660 and sum(sizes.values()) == 3769)
naive = list(df.groupby(site_col, observed=True, sort=True).groups.keys())
check("groupby(sort=True) preserves forced order (categorical dtype)",
      list(naive) == cats, str(list(naive)))

print("\n[5] clinical IDs (the row names of the expression matrix)")
# The exporter asserts ID == rownames(otta_gex()); here, that the IDs
# can serve as row names.
check("one distinct ID per patient",
      df["ID"].is_unique and len(df) == nrow, f"{len(df)}")

print("\n[6] simulated inputs (unreproducible from numpy -- fixture is the only path)")
mle = json.loads((D / "mle_poisson.json").read_text())
check("mle: 40 Poisson counts", len(mle["y"]) == 40 and all(
    isinstance(v, int) for v in mle["y"]), f"first 5 {mle['y'][:5]}")
check("mle: site split covers all 40",
      sum(len(s["y"]) for s in mle["sites"]) == 40)

qc = json.loads((D / "query_count.json").read_text())
tot = qc["expected"]["total"]
per = qc["expected"]["per_site"]
check("query-count: per-site sums to total", sum(per) == tot,
      f"{per} -> {tot}")
check("query-count: declared exact (BFV)", qc["expected"]["exact"] is True)
# Recompute the query in pandas from the shipped rows: the exported
# expectation must be reproducible from the exported data.
recomputed = []
for site in qc["sites"]:
    s = pd.DataFrame(site)
    recomputed.append(int(((s["age"] < 50) & (s["sex"] == "F")
                           & (s["bm"] < 0.2)).sum()))
check("query-count: pandas reproduces R's per-site counts",
      recomputed == per, f"{recomputed} vs {per}")

er = json.loads((D / "encrypted_regression.json").read_text())
check("encrypted-regression: n=500 aligned",
      len(er["age"]) == len(er["biomarker"]) == len(er["outcome"]) == 500)

agg = json.loads((D / "aggregation_sites.json").read_text())
check("aggregation: site sizes 1000/500/1500",
      [len(s["age"]) for s in agg["sites"]] == [1000, 500, 1500])

folds = json.loads((D / "otta_folds.json").read_text())
check("folds: one label in 1..nfolds per patient",
      len(folds["foldid"]) == nrow
      and set(folds["foldid"]) == set(range(1, folds["nfolds"] + 1)))

print("\n[7] Cox deviance and gradient reference")
cd = json.loads((D / "cox_deviance.json").read_text())
check("site order matches the clinical table", cd["site_order"] == cats)
check("three cases, each with every site",
      len(cd["cases"]) == 3
      and all([s["site"] for s in c["by_site"]] == cats for c in cd["cases"]))
check("per-site deviances sum to the total",
      all(abs(sum(s["deviance"] for s in c["by_site"]) - c["total_deviance"])
          <= 1e-9 * abs(c["total_deviance"]) for c in cd["cases"]))
check("one positive pooled standard deviation per gene",
      len(cd["sigma"]) == ncol and min(cd["sigma"]) > 0)

print("\n[8] Cox elastic net reference + tolerance ladder")
g = json.loads((D / "cox_enet_reference.json").read_text())
b_ref = np.array(g["beta_reference"])
b_one = np.array(g["fit"]["beta"])
b_thr = np.array(g["fit_threshold"]["beta"])
tol = g["tolerances"]
check("p == 513 and n_selected consistent",
      len(b_ref) == ncol and int(np.count_nonzero(b_ref)) == g["n_selected"])
check("encrypted fits select the reference genes",
      np.array_equal(b_one != 0, b_ref != 0)
      and np.array_equal(b_thr != 0, b_ref != 0))
d = np.max(np.abs(b_one - b_ref))
check("shipped fit vs reference within its tolerance",
      d <= tol["beta_vs_reference"]["value"], f"{d:.3g}")
d = np.max(np.abs(b_one - b_thr))
check("one key vs threshold keys within the CKKS tolerance",
      d <= tol["beta_enc_vs_clear"]["value"], f"{d:.3g}")
check("tolerance ladder distinguishes algorithm from CKKS",
      tol["beta_vs_reference"]["kind"] == "statistical"
      and tol["beta_enc_vs_clear"]["kind"] == "ckks"
      and tol["beta_vs_reference"]["value"] > tol["beta_enc_vs_clear"]["value"])

print("\n[9] cross-validation reference")
cv = json.loads((D / "cox_cv_reference.json").read_text())
fed, ref = cv["federated"], cv["reference"]
n_lam = len(fed["lambda"])
check("curves on the weights visited",
      len(fed["cvm"]) == len(ref["cvm"]) == n_lam
      and cv["lambda_all"][:n_lam] == fed["lambda"])
check("folds are the shipped ones",
      cv["folds"] == "otta_folds.json" and cv["nfolds"] == folds["nfolds"])
check("federated and reference choose the same weight",
      fed["index_min"] == ref["index_min"], f"{fed['index_min']}")
check("the chosen weight is the lambda of the fits",
      abs(fed["lambda"][fed["index_min"] - 1] / g["lambda"] - 1) < 1e-12)
d = np.max(np.abs(np.array(fed["cvm"]) - np.array(ref["cvm"])))
check("federated curve vs reference within its tolerance",
      d <= cv["tolerances"]["cvm_vs_python"]["value"], f"{d:.3g}")

print("\n[10] cvxr_consensus golden fixture + tolerances")
g2 = json.loads((D / "cvxr_consensus_golden.json").read_text())
z_enc, z_ref = np.array(g2["z_enc"]), np.array(g2["z_ref"])
gamma = np.array(g2["gamma_reference"])
tol = g2["tolerances"]
check("p == 513", len(z_enc) == len(z_ref) == len(gamma) == ncol)
check("same penalty weights as the Cox reference",
      g2["params"]["LAMBDA"] == g["lambda"] and g2["params"]["ALPHA"] == g["alpha"])
check("gamma_reference == beta_reference * sigma",
      np.max(np.abs(gamma - b_ref * np.array(g2["sigma"]))) < 1e-12)
check("trajectory_top has n_iter_enc rows of the eight genes",
      len(g2["trajectory_top"]) == g2["n_iter_enc"]
      and len(g2["trajectory_top"][0]) == 8 and len(g2["top8"]) == 8)
check("both runs stopped before the cap",
      max(g2["n_iter_enc"], g2["n_iter_ref"]) < g2["params"]["MAX_ITER"])
d = np.max(np.abs(z_enc - z_ref))
check("shipped z_enc vs z_ref within its tolerance",
      d <= tol["z_enc_vs_z_ref"]["value"], f"{d:.3g}")
d = np.max(np.abs(z_enc - gamma))
check("shipped z_enc vs reference within its tolerance",
      d <= tol["z_vs_reference"]["value"], f"{d:.3g}")

print("\n" + ("ALL CHECKS PASSED" if not fails
              else f"{len(fails)} FAILURES: {fails}"))
sys.exit(1 if fails else 0)

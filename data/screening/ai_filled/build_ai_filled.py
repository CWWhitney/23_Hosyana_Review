"""Assemble AI-filled sheets from raw/*.json and compute agreement.
Run from repo root: python3 data/screening/ai_filled/build_ai_filled.py
Writes only inside data/screening/ai_filled/. Tags/sim labels are read ONLY here,
after labelling, for the agreement report."""
import json, itertools
import pandas as pd

S = "data/screening"; A = S + "/ai_filled"; R = A + "/raw"
NOTE = ("AI-GENERATED. Labels produced by an independent blind AI subagent from title+abstract and criteria.md. "
        "NOT human coding. Do not report as human inter-rater reliability.")
who = ["Cory", "Dorcas", "Prajna"]
J = lambda n: json.load(open(f"{R}/{n}.json"))

crit = pd.DataFrame({"criteria": open(S + "/criteria.md").read().splitlines()})
note_sheet = pd.DataFrame({"AI_NOTE": [NOTE]})

# 1. 300-record coder sheets
labs = {}
for w in who:
    orig = pd.read_excel(f"{S}/coder_sheets/coder_{w}.xlsx", sheet_name="coding")
    m = {r["sample_no"]: r for r in J(f"{w}_AI")}
    d = orig[["sample_no", "year", "title", "abstract"]].copy()
    d["label"] = d.sample_no.map(lambda i: m[i]["label"])
    d["notes"] = d.sample_no.map(lambda i: m[i]["notes"])
    d["ai_generated"] = True
    labs[w + "_AI"] = d.set_index("sample_no").label
    with pd.ExcelWriter(f"{A}/coder_sheets/coder_{w}_AI.xlsx") as x:
        d.to_excel(x, sheet_name="coding", index=False); crit.to_excel(x, sheet_name="criteria", index=False)
        note_sheet.to_excel(x, sheet_name="AI_NOTE", index=False)

# 2. validation CSV
v = pd.read_csv(S + "/validation_sample_coding_sheet.csv")
for c, n in (("coder1", "val1_AI"), ("coder2", "val2_AI")):
    m = {r["sample_no"]: r for r in J(n)}
    v[c] = v.sample_no.map(lambda i: m[i]["label"])
    labs[c + "_AI"] = v.set_index("sample_no")[c]
v["notes"] = "AI-generated labels (two independent blind AI coders); not human coding"
v["ai_generated"] = True
v.to_csv(A + "/validation_sample_coding_sheet_AI.csv", index=False)

# 3. spot-check sheets
spot = {}
for w in who:
    orig = pd.read_excel(f"{S}/spot_check/spot_check_{w}.xlsx", sheet_name="check")
    m = {r["spot_no"]: r for r in J(f"spot_{w}_AI")}
    d = orig.copy()
    for c, k in (("C1 research", "C1"), ("C2 decision", "C2"), ("C3 uncertainty", "C3"), ("C4 method", "C4"), ("result", "result")):
        d[c] = d.no.map(lambda i: m[i][k])
    d["ai_generated"] = True
    spot[w + "_AI"] = d.set_index("no").result.sort_index()
    with pd.ExcelWriter(f"{A}/spot_check/spot_check_{w}_AI.xlsx") as x:
        d.to_excel(x, sheet_name="check", index=False); note_sheet.to_excel(x, sheet_name="AI_NOTE", index=False)

# 4. agreement
LV = ["include", "exclude", "unsure"]
def kappa(a, b, lv=LV):
    a, b = a.align(b, join='inner'); k = a.notna() & b.notna(); a, b = a[k], b[k]
    t = pd.DataFrame({'a': a.values, 'b': b.values}).groupby(['a', 'b']).size().reindex(pd.MultiIndex.from_product([lv, lv]), fill_value=0).values.reshape(len(lv), len(lv))
    n = t.sum(); po = t.trace() / n; pe = (t.sum(1) * t.sum(0)).sum() / n**2
    return n, round(po, 3), round((po - pe) / (1 - pe), 3) if pe < 1 else float("nan")
rows = []
def add(group, a, b, x, y, lv=LV):
    n, po, kp = kappa(x, y, lv); rows.append(dict(comparison=group, pair=f"{a} vs {b}", n=n, agree=po, kappa=kp))

for a, b in itertools.combinations(labs, 2):
    add("AI vs AI (300 records)", a, b, labs[a], labs[b])
for a, b in itertools.combinations(spot, 2):
    add("AI vs AI (spot check 54)", a, b, spot[a], spot[b])

sim = pd.read_csv(S + "/simulated_coders/labels_wide.csv").set_index("sample_no")
for a in ["Cory_AI", "Dorcas_AI", "Prajna_AI"]:
    for s in ["Cory_sim", "Prajna_sim", "Dorcas_sim", "consensus"]:
        add("AI vs simulated coders", a, s, labs[a], sim[s])
# NB: the manual-tag sample (346 records, human_tag_validation) shares only 4 ids with the 300-record sample,
# so no meaningful AI-vs-tag comparison exists for the 300; tags are compared on the 54 spot-check records below.
sk = pd.read_csv(S + "/spot_check_private/key.csv").set_index("spot_no")
for a in spot:
    ht = sk.human_tag.map({"keep": "include", "exclude": "exclude"})
    add("Spot check: AI vs manual tag (tag side contested by old AI screen)", a, "manual_tag", spot[a], ht)
    add("Spot check: AI vs original AI screen", a, "original_ai", spot[a], sk.ai)
out = pd.DataFrame(rows); out.to_csv(A + "/agreement_AI.csv", index=False)
pd.set_option("display.width", 200, "display.max_rows", 300, "display.max_colwidth", 80)
print(out.to_string(index=False))
print({k: v.value_counts().to_dict() for k, v in labs.items()})

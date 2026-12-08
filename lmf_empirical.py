"""
STEP A: likelihood multiplication factor (LMF) and joint return periods by COUNTING.
No copula needed, so this can be done as soon as summer_data.csv exists.

Needs summer_data.csv with columns: year, lat, lon, temp, precip
(made by data_prep/compound_events_era5.R)
Run:  python3 lmf_empirical.py
Outputs:
  lmf_empirical_results.csv   LMF, probabilities and return periods for each period,
                              with 95% bootstrap confidence intervals
  lmf_cells_empirical.csv     the same numbers for every grid cell (noisy - see guide)
  lmf_quadrant.png            hot/dry scatter for the region-average series
"""
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt

STUDY_BOX = dict(lat_min=36, lat_max=60, lon_min=-10, lon_max=15)
PERIODS = {"1950-1987": (1950, 1987), "1988-2026": (1988, 2026)}
HOT_PCT, DRY_PCT = 0.90, 0.10
N_BOOT = 2000
rng = np.random.default_rng(7)

df = pd.read_csv("summer_data.csv")
df = df[df["lat"].between(STUDY_BOX["lat_min"], STUDY_BOX["lat_max"]) &
        df["lon"].between(STUDY_BOX["lon_min"], STUDY_BOX["lon_max"])].copy()
df["period"] = np.where(df["year"] <= 1987, "1950-1987", "1988-2026")
cell = ["lat", "lon"]
print("Cells:", df.groupby(cell).ngroups, " Summers:", df["year"].nunique())

# --------------------------------------------------------------------------
# Two ways to set the thresholds (both are useful - see the guide):
#  "period"  : each period gets its own 90th/10th percentiles, so P(hot) = P(dry) = 10%
#              in both periods and the LMF measures only the LINK between heat and drought
#  "fixed"   : thresholds from 1950-1987 are used for both periods, so the later period
#              can have more hot (or dry) summers; shows the TOTAL change in risk
# --------------------------------------------------------------------------
def flag(data, mode):
    d = data.copy()
    if mode == "period":
        g = d.groupby(cell + ["period"])
        d["hot"] = d["temp"] > g["temp"].transform(lambda x: x.quantile(HOT_PCT))
        d["dry"] = d["precip"] < g["precip"].transform(lambda x: x.quantile(DRY_PCT))
    else:
        base = d[d["period"] == "1950-1987"].groupby(cell).agg(
            t90=("temp", lambda x: x.quantile(HOT_PCT)),
            s10=("precip", lambda x: x.quantile(DRY_PCT))).reset_index()
        d = d.merge(base, on=cell)
        d["hot"] = d["temp"] > d["t90"]
        d["dry"] = d["precip"] < d["s10"]
    d["both"] = d["hot"] & d["dry"]
    d["either"] = d["hot"] | d["dry"]
    return d

def summarise(counts):
    """counts: per-year table with columns n, hot, dry, both, either (sums over cells)."""
    n = counts["n"].sum()
    p_hot, p_dry = counts["hot"].sum() / n, counts["dry"].sum() / n
    p_and, p_or = counts["both"].sum() / n, counts["either"].sum() / n
    return dict(p_hot=p_hot, p_dry=p_dry, p_and=p_and, p_or=p_or,
                lmf=p_and / (p_hot * p_dry) if p_hot * p_dry > 0 else np.nan,
                # how many times more common than the 1-in-100 chance expected if hot and
                # dry were independent with 10% each (useful with FIXED thresholds)
                times_1in100=p_and / ((1 - HOT_PCT) * DRY_PCT),
                T_and_years=1 / p_and if p_and > 0 else np.inf,
                T_or_years=1 / p_or if p_or > 0 else np.inf)

results, cell_rows = [], []
for mode in ["period", "fixed"]:
    d = flag(df, mode)
    per_year = d.groupby(["period", "year"]).agg(
        n=("hot", "size"), hot=("hot", "sum"), dry=("dry", "sum"),
        both=("both", "sum"), either=("either", "sum")).reset_index()
    boot_lmf = {}
    for pname in PERIODS:
        py = per_year[per_year["period"] == pname].reset_index(drop=True)
        est = summarise(py)
        # Bootstrap: resample whole SUMMERS (keeps neighbouring cells together)
        b = [summarise(py.iloc[rng.integers(0, len(py), len(py))])["lmf"]
             for _ in range(N_BOOT)]
        boot_lmf[pname] = np.array(b)
        est.update(threshold_mode=mode, period=pname, summers=len(py),
                   lmf_lo95=np.nanpercentile(b, 2.5), lmf_hi95=np.nanpercentile(b, 97.5))
        results.append(est)
    # Change in LMF between periods, with bootstrap interval and a permutation test
    dl = boot_lmf["1988-2026"] - boot_lmf["1950-1987"]
    obs_change = results[-1]["lmf"] - results[-2]["lmf"]
    allyears = per_year.copy()
    n_early = (allyears["period"] == "1950-1987").sum()
    perm = []
    for _ in range(N_BOOT):
        lab = rng.permutation(len(allyears))
        perm.append(summarise(allyears.iloc[lab[n_early:]])["lmf"]
                    - summarise(allyears.iloc[lab[:n_early]])["lmf"])
    p_perm = (np.sum(np.abs(perm) >= abs(obs_change)) + 1) / (N_BOOT + 1)
    results.append(dict(threshold_mode=mode, period="change (later - earlier)",
                        lmf=obs_change, lmf_lo95=np.nanpercentile(dl, 2.5),
                        lmf_hi95=np.nanpercentile(dl, 97.5), perm_p=p_perm))
    # per-cell numbers (for maps)
    for (la, lo, pname), g in d.groupby(cell + ["period"]):
        ph, pd_, pa = g["hot"].mean(), g["dry"].mean(), g["both"].mean()
        cell_rows.append(dict(threshold_mode=mode, lat=la, lon=lo, period=pname,
                              n_both=int(g["both"].sum()), p_and=pa,
                              lmf=pa / (ph * pd_) if ph * pd_ > 0 else np.nan))

res = pd.DataFrame(results)
cols = ["threshold_mode", "period", "summers", "p_hot", "p_dry", "p_and", "times_1in100", "lmf",
        "lmf_lo95", "lmf_hi95", "perm_p", "T_and_years", "p_or", "T_or_years"]
res = res[[c for c in cols if c in res.columns]]
res.round(4).to_csv("lmf_empirical_results.csv", index=False)
pd.DataFrame(cell_rows).round(4).to_csv("lmf_cells_empirical.csv", index=False)
pd.set_option("display.width", 200)
print(res.round(3).to_string(index=False))
print("\nSaved lmf_empirical_results.csv and lmf_cells_empirical.csv")

# --------------------------------------------------------------------------
# Quadrant plot for the region-average series (one dot per summer)
# --------------------------------------------------------------------------
reg = df.groupby("year")[["temp", "precip"]].mean()
t90, s10 = reg["temp"].quantile(HOT_PCT), reg["precip"].quantile(DRY_PCT)
fig, ax = plt.subplots(figsize=(6.5, 5.5))
for (y0, y1), colour in [((1950, 1987), "#4F81BD"), ((1988, 2026), "#C0504D")]:
    s = reg.loc[y0:y1]
    ax.scatter(s["precip"], s["temp"], color=colour, s=22, label=f"{y0}-{y1}")
ax.axhline(t90, color="grey", ls="--", lw=1)
ax.axvline(s10, color="grey", ls="--", lw=1)
for y in reg.index[(reg["temp"] > t90) & (reg["precip"] < s10)]:
    ax.annotate(str(y), (reg.loc[y, "precip"], reg.loc[y, "temp"]), fontsize=8)
ax.text(0.02, 0.97, "hot AND dry", transform=ax.transAxes, va="top", color="#C0504D")
ax.set_xlabel("Region-average summer rainfall, mm (low = dry)")
ax.set_ylabel("Region-average summer temperature")
ax.set_title("Summers in the hot-and-dry corner (dashed = 90th / 10th percentiles)")
ax.legend()
plt.tight_layout()
plt.savefig("lmf_quadrant.png", dpi=200)
plt.show()

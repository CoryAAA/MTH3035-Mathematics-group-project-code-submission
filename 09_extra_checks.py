# step 9: extra checks quoted in the report
# 1. fisher test - has each driver's correlation changed between the periods?
# 2. ridging with no trend removed (region minus whole map) - has ridging changed?
# 3. study box moved a few degrees - does the ridge result still hold?
from tools import *

d = pd.read_csv(path("tables", "all_together.csv"), index_col="year")
(n1, (a1, b1)), (n2, (a2, b2)) = list(PERIODS.items())
lines = []

# 1. fisher z test on the spearman correlations in each period
rows = []
for x in ["ridge_index", "blocking_west", "blocking_scandi", "nao"]:
    r1 = stats.spearmanr(d.loc[a1:b1, x], d.loc[a1:b1, "compound_pct"])[0]
    r2 = stats.spearmanr(d.loc[a2:b2, x], d.loc[a2:b2, "compound_pct"])[0]
    m1, m2 = len(d.loc[a1:b1]), len(d.loc[a2:b2])
    z = (np.arctanh(r1) - np.arctanh(r2)) / np.sqrt(1 / (m1 - 3) + 1 / (m2 - 3))
    p = 2 * stats.norm.sf(abs(z))
    rows.append([x, r1, r2, z, p])
fish = pd.DataFrame(rows, columns=["driver", "rho_" + n1, "rho_" + n2, "z", "p"])
lines += ["FISHER TEST, CHANGE IN CORRELATION", fish.round(3).to_string(index=False), ""]

# 2. ridging without removing the trend: study box mean minus whole map mean
z, lat, lon, dates = load_z()
years = dates.year.values
yrs = np.unique(years)
mean = np.array([z[years == y].mean(0) for y in yrs])
full = (lat.min(), lat.max(), lon.min(), lon.max())
box = box_avg(mean, lat, lon, STUDY_BOX)
whole = box_avg(mean, lat, lon, full)
rel = pd.Series(box - whole, index=yrs)
e = (yrs >= a1) & (yrs <= b1)
l = (yrs >= a2) & (yrs <= b2)
diff, p = perm_test(rel[l], rel[e])
lines += ["RIDGING WITH NO TREND REMOVED (m)",
          "box mean rise: %.1f   whole map rise: %.1f" % (box[l].mean() - box[e].mean(), whole[l].mean() - whole[e].mean()),
          "box minus whole map: %s %.1f   %s %.1f   difference %.1f   perm p %.3f"
          % (n1, rel[e].mean(), n2, rel[l].mean(), diff, p), ""]

# 3. move the study box and redo the ridge correlation
df = pd.read_csv(os.path.join(FOLDER, "summer_data.csv"))
df = df[(df.year >= FIRST_YEAR) & (df.year <= LAST_YEAR)]
df["hot"] = df.temp > df.groupby(["lat", "lon"]).temp.transform(lambda x: x.quantile(HOT))
df["dry"] = df.precip < df.groupby(["lat", "lon"]).precip.transform(lambda x: x.quantile(DRY))
df["both"] = df.hot & df.dry
df["w"] = np.cos(np.radians(df.lat))
an = np.load(path("data", "z500_summer.npz"))
rows = []
for bx in [STUDY_BOX, (42, 58, -5, 15), (40, 60, -10, 20), (36, 55, -10, 15)]:
    b = df[(df.lat >= bx[0]) & (df.lat <= bx[1]) & (df.lon >= bx[2]) & (df.lon <= bx[3])]
    comp = ((b.both * b.w).groupby(b.year).sum() / b.w.groupby(b.year).sum() * 100).loc[an["years"]]
    ridge = box_avg(an["anom"], an["lat"], an["lon"], bx)
    r = stats.spearmanr(ridge, comp)[0]
    rd = stats.spearmanr(detrend(ridge), detrend(comp.values))[0]
    rows.append([str(bx), r, rd])
sens = pd.DataFrame(rows, columns=["box (lat1, lat2, lon1, lon2)", "rho", "rho_detrended"])
lines += ["RIDGE CORRELATION WITH THE BOX MOVED", sens.round(2).to_string(index=False)]

open(path("tables", "EXTRA_CHECKS.txt"), "w").write("\n".join(lines))
print("\n".join(lines))

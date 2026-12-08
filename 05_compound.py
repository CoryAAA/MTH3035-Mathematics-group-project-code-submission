# step 5: hot and dry summers from summer_data.csv (made by data_prep/compound_events_era5.R)
# hot = temp above that grid cell's 90th percentile, dry = rain below its 10th percentile
from tools import *

df = pd.read_csv(os.path.join(FOLDER, "summer_data.csv"))
df = df[(df.year >= FIRST_YEAR) & (df.year <= LAST_YEAR)]
print("cells:", df.groupby(["lat", "lon"]).ngroups, " years:", df.year.min(), "-", df.year.max())

df["hot"] = df.temp > df.groupby(["lat", "lon"]).temp.transform(lambda x: x.quantile(HOT))
df["dry"] = df.precip < df.groupby(["lat", "lon"]).precip.transform(lambda x: x.quantile(DRY))
df["both"] = df.hot & df.dry
df["w"] = np.cos(np.radians(df.lat))

b = df[(df.lat >= STUDY_BOX[0]) & (df.lat <= STUDY_BOX[1]) & (df.lon >= STUDY_BOX[2]) & (df.lon <= STUDY_BOX[3])]
print("cells in study box:", b.groupby(["lat", "lon"]).ngroups)

out = pd.DataFrame()
for col in ["hot", "dry", "both"]:
    out[col + "_pct"] = (b[col] * b.w).groupby(b.year).sum() / b.w.groupby(b.year).sum() * 100
out = out.rename(columns={"both_pct": "compound_pct"})
out["major"] = (out.compound_pct >= out.compound_pct.quantile(1 - MAJOR)).astype(int)
out.index.name = "year"
out.round(3).to_csv(path("tables", "compound_summers.csv"))

# how often each cell was compound in each period (for a map)
cells = df.groupby(["lat", "lon"]).size().reset_index()[["lat", "lon"]]
for name, (a, c) in PERIODS.items():
    s = df[(df.year >= a) & (df.year <= c)].groupby(["lat", "lon"]).both.mean() * 100
    cells = cells.merge(s.rename(name).reset_index(), on=["lat", "lon"])
p = list(PERIODS)
cells["change"] = cells[p[1]] - cells[p[0]]
cells.round(2).to_csv(path("tables", "compound_cells.csv"), index=False)

print(out.round(1).to_string())
print("major summers:", list(out.index[out.major == 1]))

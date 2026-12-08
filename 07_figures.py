# step 7: main figures
from tools import *

d = pd.read_csv(path("tables", "all_together.csv"), index_col="year")
corr = pd.read_csv(path("tables", "correlations.csv"))
zs = np.load(path("data", "z500_summer.npz"))
anom, zyrs, lat, lon = zs["anom"], zs["years"], zs["lat"], zs["lon"]
bl = np.load(path("data", "blocking_maps.npz"))
bfreq, byrs, blat, blon = bl["freq"], bl["years"], bl["lat"], bl["lon"]
major = list(d.index[d.major == 1])
cols = ["tab:blue", "tab:red"]

# fig 1: compound summers over time
fig, ax = plt.subplots(2, 1, figsize=(12, 7), sharex=True)
ax[0].bar(d.index, d.compound_pct, color=["tab:red" if m else "pink" for m in d.major])
for y in major:
    ax[0].text(y, d.compound_pct.loc[y] + 0.5, str(y), ha="center", fontsize=8)
for name, (a, b) in PERIODS.items():
    m = d.compound_pct.loc[a:b].mean()
    ax[0].plot([a, b], [m, m], "k--")
    ax[0].text(a, m + 0.5, name + " mean %.1f%%" % m, fontsize=9)
ax[0].set_ylabel("% of region hot and dry")
ax[0].set_title("hot and dry summers in the study region (dark = major)")
ax[1].plot(d.index, d.hot_pct, "tab:red", label="hot")
ax[1].plot(d.index, d.dry_pct, "tab:blue", label="dry")
ax[1].set_ylabel("% of region")
ax[1].legend()
save(fig, "fig01_compound_timeline.png")

# fig 2: each driver against compound area
fig, axes = plt.subplots(2, 2, figsize=(11, 9))
for ax, x in zip(axes.flat, ["ridge_index", "blocking_west", "blocking_scandi", "nao"]):
    for i, (name, (a, b)) in enumerate(PERIODS.items()):
        ax.scatter(d[x].loc[a:b], d.compound_pct.loc[a:b], s=20, c=cols[i], label=name)
    for y in CASE_YEARS:
        if y in d.index:
            ax.annotate(str(y), (d[x].loc[y], d.compound_pct.loc[y]), fontsize=8)
    r = corr[(corr.period == "all") & (corr.driver == x)].iloc[0]
    ax.set_title("%s  rho=%.2f p=%.3f (detrended %.2f)" % (x, r.rho, r.p, r.rho_detrended), fontsize=10)
    ax.set_xlabel(x)
    ax.set_ylabel("% hot and dry")
axes[0, 0].legend()
plt.tight_layout()
save(fig, "fig02_drivers_scatter.png")

# fig 3: composite z500 anomaly in major summers (all, and each period)
groups = [("all major", major)] + [(n, [y for y in major if a <= y <= b]) for n, (a, b) in PERIODS.items()]
fig, axes = map_axes(1, 3, (19, 4.5))
for ax, (title, yrs) in zip(axes[0], groups):
    idx = np.where(np.isin(zyrs, yrs))[0]
    if len(idx) == 0:
        ax.set_title(title + " (no major summers)")
        continue
    p = perm_map(anom, idx) if len(idx) >= 3 else None
    draw(ax, lon, lat, anom[idx].mean(0), 60, "%s (n=%d)" % (title, len(idx)), p=p, boxes=[(STUDY_BOX, "g")])
save(fig, "fig03_composite_maps.png")

# fig 4: case study summers
fig, axes = map_axes(2, 2, (13, 8.5))
for ax, y in zip(axes.flat, CASE_YEARS):
    i = list(zyrs).index(y)
    draw(ax, lon, lat, anom[i], 100, "summer %d" % y, boxes=[(STUDY_BOX, "g")])
save(fig, "fig04_case_studies.png")

# fig 5: where blocking happens
fig, axes = map_axes(1, 1, (10, 5.5))
draw(axes[0, 0], blon, blat, bfreq.mean(0), bfreq.mean(0).max(), "average % of summer days blocked",
     cmap="Reds", vmin=0, boxes=[(WEST_BOX, "k"), (SCANDI_BOX, "purple"), (STUDY_BOX, "g")], label="%")
save(fig, "fig05_blocking_map.png")

# fig 6: extra blocking in major summers
mi = np.isin(byrs, major)
diff = bfreq[mi].mean(0) - bfreq[~mi].mean(0)
fig, axes = map_axes(1, 1, (10, 5.5))
draw(axes[0, 0], blon, blat, diff, np.abs(diff).max(), "blocked days: major summers minus others",
     cmap="PuOr_r", p=perm_map(bfreq, np.where(mi)[0]),
     boxes=[(WEST_BOX, "k"), (SCANDI_BOX, "purple"), (STUDY_BOX, "g")], label="% points")
save(fig, "fig06_blocking_major_minus_rest.png")

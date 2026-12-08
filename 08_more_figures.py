# step 8: extra figures / other ways of looking at the results
from tools import *

d = pd.read_csv(path("tables", "all_together.csv"), index_col="year")
zs = np.load(path("data", "z500_summer.npz"))
anom, zyrs, lat, lon = zs["anom"], zs["years"], zs["lat"], zs["lon"]
bl = np.load(path("data", "blocking_maps.npz"))
bfreq, byrs, blat, blon = bl["freq"], bl["years"], bl["lat"], bl["lon"]
daily = pd.read_csv(path("tables", "blocking_daily.csv"))
cells = pd.read_csv(path("tables", "compound_cells.csv"))
major = list(d.index[d.major == 1])
p1, p2 = list(PERIODS)

# match the map years to the table years
zi = np.isin(zyrs, d.index)
bi = np.isin(byrs, d.index)
comp_z = d.compound_pct.loc[zyrs[zi]].values
comp_b = d.compound_pct.loc[byrs[bi]].values

# fig 7: where does high pressure go with hot and dry summers? (correlation at every point)
rho, p = corr_map(anom[zi], comp_z)
fig, axes = map_axes(1, 1, (10, 5.5))
draw(axes[0, 0], lon, lat, rho, 0.7, "correlation: z500 anomaly vs % hot and dry (detrended)", p=p,
     boxes=[(STUDY_BOX, "g")], label="rho")
save(fig, "fig07_where_pressure_matters.png")

# fig 8: where does blocking go with hot and dry summers?
rho, p = corr_map(bfreq[bi], comp_b)
rho[np.isnan(rho)] = 0
fig, axes = map_axes(1, 1, (10, 5.5))
draw(axes[0, 0], blon, blat, rho, 0.6, "correlation: blocked days vs % hot and dry (detrended)", p=p,
     boxes=[(WEST_BOX, "k"), (SCANDI_BOX, "purple"), (STUDY_BOX, "g")], label="rho")
save(fig, "fig08_where_blocking_matters.png")

# fig 9: blocking calendar, every day of every summer
fig, axes = plt.subplots(1, 2, figsize=(14, 9), sharey=True)
for ax, col, title in zip(axes, ["west", "scandi"], ["west box", "scandinavia box"]):
    grid = daily.pivot(index="year", columns="day", values=col)
    m = ax.imshow(grid.values, aspect="auto", cmap="Reds", vmin=0, vmax=60,
                  extent=[0.5, grid.shape[1] + 0.5, grid.index.max() + 0.5, grid.index.min() - 0.5])
    ax.set_xticks([1, 31, 62, 92])
    ax.set_xticklabels(["1 Jun", "1 Jul", "1 Aug", "31 Aug"])
    ax.set_title("blocking calendar, " + title)
    for y in major:
        ax.annotate("<", (grid.shape[1] + 1, y), fontsize=8, color="k", va="center", annotation_clip=False)
plt.colorbar(m, ax=axes, label="% of box blocked")
axes[0].set_ylabel("year (< = major compound summer)")
save(fig, "fig09_blocking_calendar.png")

# fig 10: all drivers through time with major summers shaded
fig, axes = plt.subplots(5, 1, figsize=(12, 11), sharex=True)
for ax, x in zip(axes, ["compound_pct", "ridge_index", "blocking_west", "blocking_scandi", "nao"]):
    ax.bar(d.index, d[x], color=["tab:red" if v > 0 else "tab:blue" for v in d[x]] if x in ["ridge_index", "nao"] else "grey")
    for y in major:
        ax.axvspan(y - 0.5, y + 0.5, color="gold", alpha=0.4)
    ax.set_ylabel(x, fontsize=9)
axes[0].set_title("drivers through time (yellow = major compound summers)")
save(fig, "fig10_drivers_timeline.png")

# fig 11: dose response - compound area for each fifth of the ridge index
q = pd.qcut(d.ridge_index, 5, labels=["weakest", "2", "3", "4", "strongest"])
rng = np.random.default_rng(1)
means, lo, hi = [], [], []
for g in q.cat.categories:
    v = d.compound_pct[q == g].values
    boot = [rng.choice(v, len(v)).mean() for i in range(2000)]
    means.append(v.mean())
    lo.append(v.mean() - np.percentile(boot, 2.5))
    hi.append(np.percentile(boot, 97.5) - v.mean())
fig, ax = plt.subplots(figsize=(8, 5))
ax.bar(q.cat.categories, means, yerr=[lo, hi], color="tab:red", capsize=5)
ax.set_xlabel("ridge index (fifths of all summers)")
ax.set_ylabel("mean % of region hot and dry")
ax.set_title("stronger ridge = more hot and dry (error bars 95% bootstrap)")
save(fig, "fig11_ridge_dose_response.png")

# fig 12: rolling 21 year correlation with compound area
fig, ax = plt.subplots(figsize=(11, 5))
for x in ["ridge_index", "blocking_west", "blocking_scandi", "nao"]:
    r = []
    yrs = d.index[10:-10]
    for y in yrs:
        s = d.loc[y - 10:y + 10]
        r.append(stats.spearmanr(s[x], s.compound_pct)[0])
    ax.plot(yrs, r, label=x)
ax.axhline(0, color="k", lw=0.8)
ax.axhline(0.43, color="grey", ls=":")
ax.text(yrs[0], 0.45, "about p=0.05 for 21 years", fontsize=8)
ax.set_ylabel("rho (21 year window)")
ax.set_title("has the link changed over time?")
ax.legend()
save(fig, "fig12_rolling_correlation.png")

# fig 13: heat vs drought each summer, coloured by ridge
fig, ax = plt.subplots(figsize=(8, 6.5))
sc = ax.scatter(d.dry_pct, d.hot_pct, c=d.ridge_index, cmap="RdBu_r", vmin=-2.5, vmax=2.5, s=20 + d.compound_pct * 8,
                edgecolor="k", lw=0.4)
for y in major:
    ax.annotate(str(y), (d.dry_pct.loc[y], d.hot_pct.loc[y]), fontsize=8)
plt.colorbar(sc, label="ridge index")
ax.set_xlabel("% of region dry")
ax.set_ylabel("% of region hot")
ax.set_title("each summer: how hot, how dry (dot size = % both)")
save(fig, "fig13_heat_vs_drought.png")

# fig 14: what pattern does the NAO give vs what pattern do compound summers have
nao = d.nao.loc[zyrs[zi]].values
a = anom[zi]
pos = nao >= np.percentile(nao, 66.7)
neg = nao <= np.percentile(nao, 33.3)
mi = np.isin(zyrs[zi], major)
fig, axes = map_axes(1, 2, (16, 4.8))
draw(axes[0, 0], lon, lat, a[pos].mean(0) - a[neg].mean(0), 60, "NAO+ summers minus NAO- summers", boxes=[(STUDY_BOX, "g")])
draw(axes[0, 1], lon, lat, a[mi].mean(0), 60, "major compound summers", boxes=[(STUDY_BOX, "g")])
save(fig, "fig14_nao_pattern_vs_compound_pattern.png")

# fig 15: every major summer on its own
n = len(major)
nc = 4
nr = int(np.ceil(n / nc))
fig, axes = map_axes(nr, nc, (20, 3.6 * nr))
for ax, y in zip(axes.flat, major):
    i = list(zyrs).index(y)
    draw(ax, lon, lat, anom[i], 100, "%d (%.0f%% hot+dry)" % (y, d.compound_pct.loc[y]), boxes=[(STUDY_BOX, "g")])
for ax in list(axes.flat)[n:]:
    ax.set_visible(False)
save(fig, "fig15_every_major_summer.png")

# fig 16: did blocking change between the periods? (with significance)
a1, b1 = PERIODS[p1]
a2, b2 = PERIODS[p2]
f1 = bfreq[(byrs >= a1) & (byrs <= b1)]
f2 = bfreq[(byrs >= a2) & (byrs <= b2)]
diff = f2.mean(0) - f1.mean(0)
both = np.concatenate([f1, f2])
rng = np.random.default_rng(1)
count = np.zeros(diff.shape)
for i in range(N_PERM_MAP):
    o = rng.permutation(len(both))
    count += abs(both[o[len(f1):]].mean(0) - both[o[:len(f1)]].mean(0)) >= abs(diff)
p = (count + 1) / (N_PERM_MAP + 1)
fig, axes = map_axes(1, 1, (10, 5.5))
draw(axes[0, 0], blon, blat, diff, np.abs(diff).max(), "change in blocked days, %s minus %s" % (p2, p1),
     cmap="PuOr_r", p=p, boxes=[(WEST_BOX, "k"), (SCANDI_BOX, "purple"), (STUDY_BOX, "g")], label="% points")
save(fig, "fig16_blocking_change.png")

# fig 17: where hot and dry summers happen, each period and the change
fig, axes = map_axes(1, 3, (19, 5))
for ax, col, vmax, cmap in zip(axes[0], [p1, p2, "change"], [15, 15, 15], ["YlOrRd", "YlOrRd", "PuOr_r"]):
    g = cells.pivot(index="lat", columns="lon", values=col)
    draw(ax, g.columns.values, g.index.values, g.values, vmax, "% of summers hot and dry: " + col,
         cmap=cmap, vmin=0 if col != "change" else None, boxes=[(STUDY_BOX, "g")], label="%")
save(fig, "fig17_compound_frequency_maps.png")

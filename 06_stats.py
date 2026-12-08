# step 6: are the drivers linked to the hot and dry summers?
from tools import *

d = pd.read_csv(path("tables", "blocking_per_summer.csv"), index_col="year")
d = d.join(pd.read_csv(path("tables", "ridge_index.csv"), index_col="year"))
d = d.join(pd.read_csv(path("tables", "nao_summer.csv"), index_col="year"))
d = d.join(pd.read_csv(path("tables", "compound_summers.csv"), index_col="year"))
d = d.dropna()
d.to_csv(path("tables", "all_together.csv"))

drivers = ["ridge_index", "blocking_west", "blocking_scandi", "nao"]
periods = dict(PERIODS)
periods["all"] = (FIRST_YEAR, LAST_YEAR)
lines = ["summers: %d-%d (%d)" % (d.index.min(), d.index.max(), len(d)),
         "major summers: " + str(list(d.index[d.major == 1])), ""]

# 1. spearman correlation with compound area (raw and detrended)
rows = []
for pn, (a, b) in periods.items():
    s = d.loc[a:b]
    for x in drivers:
        r, p = stats.spearmanr(s[x], s.compound_pct)
        rd, pd_ = stats.spearmanr(detrend(s[x].values), detrend(s.compound_pct.values))
        rows.append([pn, x, len(s), r, p, rd, pd_])
corr = pd.DataFrame(rows, columns=["period", "driver", "n", "rho", "p", "rho_detrended", "p_detrended"])
corr.round(4).to_csv(path("tables", "correlations.csv"), index=False)
lines += ["CORRELATIONS", corr.round(3).to_string(index=False), ""]

# 2. top third of each driver vs the rest
rows = []
for pn, (a, b) in periods.items():
    s = d.loc[a:b]
    for x in drivers:
        high = s[x] >= s[x].quantile(2 / 3)
        diff, p = perm_test(s.compound_pct[high], s.compound_pct[~high])
        rows.append([pn, x, s.compound_pct[high].mean(), s.compound_pct[~high].mean(), p])
hvr = pd.DataFrame(rows, columns=["period", "driver", "compound_high", "compound_rest", "perm_p"])
hvr.round(4).to_csv(path("tables", "high_vs_rest.csv"), index=False)
lines += ["TOP THIRD OF DRIVER VS REST (% of region hot and dry)", hvr.round(3).to_string(index=False), ""]

# 3. change between the periods
(n1, (a1, b1)), (n2, (a2, b2)) = list(PERIODS.items())
rows = []
for x in drivers + ["hot_pct", "dry_pct", "compound_pct"]:
    diff, p = perm_test(d.loc[a2:b2, x], d.loc[a1:b1, x])
    rows.append([x, d.loc[a1:b1, x].mean(), d.loc[a2:b2, x].mean(), p])
chg = pd.DataFrame(rows, columns=["variable", n1, n2, "perm_p"])
chg.round(4).to_csv(path("tables", "period_change.csv"), index=False)
lines += ["CHANGE BETWEEN PERIODS", chg.round(3).to_string(index=False)]

open(path("tables", "SUMMARY.txt"), "w").write("\n".join(lines))
print("\n".join(lines))

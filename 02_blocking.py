# step 2: blocking index (Tibaldi and Molteni 1990, 2D version Scherrer et al 2006)
from tools import *

z, lat, lon, dates = load_z()
years = dates.year.values

# heights 15 degrees south and north (grid is 1 degree so 15 points)
zc = z[:, 15:-15]
zs = z[:, :-30]
zn = z[:, 30:]
blat = lat[15:-15]   # 40 to 70N
ghgs = (zc - zs) / 15
ghgn = (zn - zc) / 15
blocked = (ghgs > 0) & (ghgn < -10)


def five_days(b):
    # keep a day only if it is in a run of 5+ blocked days
    keep = np.zeros(b.shape, dtype=bool)
    for t in range(len(b) - 4):
        run = b[t] & b[t + 1] & b[t + 2] & b[t + 3] & b[t + 4]
        for k in range(5):
            keep[t + k] = keep[t + k] | run
    return keep


yrs = np.unique(years)
freq = np.zeros((len(yrs), len(blat), len(lon)))
for i, y in enumerate(yrs):
    blocked[years == y] = five_days(blocked[years == y])   # each summer on its own
    freq[i] = blocked[years == y].mean(0) * 100

np.savez_compressed(path("data", "blocking_maps.npz"), freq=freq, years=yrs, lat=blat, lon=lon)

daily = pd.DataFrame({"date": dates.strftime("%Y-%m-%d"), "year": years})
daily["day"] = daily.groupby("year").cumcount() + 1
daily["west"] = box_avg(blocked * 100.0, blat, lon, WEST_BOX)
daily["scandi"] = box_avg(blocked * 100.0, blat, lon, SCANDI_BOX)
daily.to_csv(path("tables", "blocking_daily.csv"), index=False)

summer = pd.DataFrame({"year": yrs,
                       "blocking_west": box_avg(freq, blat, lon, WEST_BOX),
                       "blocking_scandi": box_avg(freq, blat, lon, SCANDI_BOX)})
summer.round(3).to_csv(path("tables", "blocking_per_summer.csv"), index=False)
print(summer.round(2).to_string(index=False))
print("max blocking anywhere:", round(freq.mean(0).max(), 1), "% of days")

# step 3: summer mean 500 hPa height, warming trend removed, and the ridge index
from tools import *

z, lat, lon, dates = load_z()
years = dates.year.values
yrs = np.unique(years)

mean = np.array([z[years == y].mean(0) for y in yrs])
anom = detrend(mean)
anom = anom - anom.mean(0)
np.savez_compressed(path("data", "z500_summer.npz"), anom=anom, years=yrs, lat=lat, lon=lon)

r = box_avg(anom, lat, lon, STUDY_BOX)
ridge = pd.DataFrame({"year": yrs, "ridge_index": r / r.std()})
ridge.round(3).to_csv(path("tables", "ridge_index.csv"), index=False)
print(ridge.round(2).to_string(index=False))

# step 1: read all the era5 500 hPa files (with or without .nc) and save one daily 1 degree file
import glob
import numpy as np
import pandas as pd
import xarray as xr
from config import *

files = [f for f in sorted(glob.glob(os.path.join(FOLDER, "era5 pressure*")))
         if not f.endswith((".py", ".csv", ".txt", ".zip"))]
print("files found:", len(files))

lat = np.arange(25, 86, 1.0)
lon = np.arange(-60, 61, 1.0)
all_z = []
all_dates = []

for f in files:
    if open(f, "rb").read(2) == b"PK":
        print("STOP:", os.path.basename(f), "is a zip file, unzip it first")
        raise SystemExit
    ds = xr.open_dataset(f, engine="netcdf4", chunks={})
    z = ds["z"]

    # different downloads name things differently
    if "valid_time" in z.dims:
        z = z.rename({"valid_time": "time"})
    if "pressure_level" in z.dims:
        z = z.isel(pressure_level=0)
    if "level" in z.dims:
        z = z.isel(level=0)
    if "expver" in z.dims:
        z = z.max("expver")
    if "number" in z.dims:
        z = z.isel(number=0)
    if z.longitude.max() > 180:
        z = z.assign_coords(longitude=((z.longitude + 180) % 360) - 180)
    z = z.sortby("latitude").sortby("longitude")

    # if hourly, keep 12:00 only
    t = pd.to_datetime(z.time.values)
    if len(t) > len(np.unique(t.date)):
        z = z.isel(time=np.where(t.hour == 12)[0])
        t = pd.to_datetime(z.time.values)
    z = z.isel(time=np.where(t.month.isin([6, 7, 8]))[0])

    z = z.sel(latitude=lat, longitude=lon, method="nearest")
    vals = z.values / 9.80665
    t = pd.to_datetime(z.time.values).normalize()
    print(os.path.basename(f), len(t), "days", t.min().date(), "to", t.max().date())
    all_z.append(vals.astype("float32"))
    all_dates.extend(list(t))

z = np.concatenate(all_z)
dates = pd.DatetimeIndex(all_dates)
order = np.argsort(dates)
z = z[order]
dates = dates[order]
keep = ~dates.duplicated() & (dates.year >= FIRST_YEAR) & (dates.year <= LAST_YEAR)
z = z[keep]
dates = dates[keep]

print("total days:", len(dates), "(should be", (LAST_YEAR - FIRST_YEAR + 1) * 92, ")")
print("mean height:", round(float(np.nanmean(z))), "m (should be about 5700)")
counts = pd.Series(dates.year).value_counts()
print("years with missing days:", list(counts[counts < 92].index))

np.savez_compressed(os.path.join(OUT, "data", "z500_daily.npz"), z=z, lat=lat, lon=lon,
                    dates=dates.strftime("%Y-%m-%d").values.astype("U10"))
print("saved outputs/data/z500_daily.npz")

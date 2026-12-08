import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from scipy import stats
from config import *

try:
    import cartopy.crs as ccrs
    proj = ccrs.PlateCarree()
except:
    proj = None


def path(sub, name):
    return os.path.join(OUT, sub, name)


def load_z():
    d = np.load(path("data", "z500_daily.npz"))
    return d["z"], d["lat"], d["lon"], pd.to_datetime(d["dates"])


def box_avg(field, lat, lon, box):
    # area weighted average over a box, field is (..., lat, lon)
    la = (lat >= box[0]) & (lat <= box[1])
    lo = (lon >= box[2]) & (lon <= box[3])
    f = field[..., la, :][..., lo]
    w = np.cos(np.radians(lat[la]))[:, None] * np.ones(lo.sum())
    return (f * w).sum(axis=(-2, -1)) / w.sum()


def detrend(a):
    # remove straight line trend along first axis
    a = np.array(a, dtype=float)
    n = a.shape[0]
    x = np.arange(n) - (n - 1) / 2
    flat = a.reshape(n, -1)
    slope = (x[:, None] * (flat - flat.mean(0))).sum(0) / (x ** 2).sum()
    return (flat - slope * x[:, None]).reshape(a.shape)


def perm_test(a, b, n=N_PERM):
    # difference in means a - b and two sided permutation p value
    rng = np.random.default_rng(1)
    a = np.array(a, dtype=float)
    b = np.array(b, dtype=float)
    obs = a.mean() - b.mean()
    allv = np.concatenate([a, b])
    count = 0
    for i in range(n):
        rng.shuffle(allv)
        if abs(allv[:len(a)].mean() - allv[len(a):].mean()) >= abs(obs):
            count += 1
    return obs, (count + 1) / (n + 1)


def perm_map(field, idx, n=N_PERM_MAP):
    # p value at each grid point for mean over chosen years vs random years
    rng = np.random.default_rng(1)
    obs = field[idx].mean(0)
    count = np.zeros(obs.shape)
    for i in range(n):
        pick = rng.choice(field.shape[0], len(idx), replace=False)
        count += abs(field[pick].mean(0)) >= abs(obs)
    return (count + 1) / (n + 1)


def corr_map(field, series):
    # spearman correlation at every grid point (both detrended), returns rho and p
    f = stats.rankdata(detrend(field), axis=0)
    s = stats.rankdata(detrend(series))
    f = f - f.mean(0)
    s = s - s.mean()
    with np.errstate(invalid="ignore"):
        rho = (f * s[:, None, None]).sum(0) / np.sqrt((f ** 2).sum(0) * (s ** 2).sum())
    n = len(series)
    t = rho * np.sqrt((n - 2) / (1 - rho ** 2 + 1e-12))
    p = 2 * stats.t.sf(abs(t), n - 2)
    return rho, p


def map_axes(nr, nc, size):
    if proj:
        return plt.subplots(nr, nc, figsize=size, squeeze=False, subplot_kw={"projection": proj})
    return plt.subplots(nr, nc, figsize=size, squeeze=False)


def draw(ax, lon, lat, f, vmax, title, cmap="RdBu_r", vmin=None, p=None, boxes=[], label="m"):
    if vmin is None:
        vmin = -vmax
    kw = {"transform": proj} if proj else {}
    m = ax.pcolormesh(lon, lat, f, cmap=cmap, vmin=vmin, vmax=vmax, shading="nearest", **kw)
    if p is not None:
        yy, xx = np.meshgrid(lat, lon, indexing="ij")
        s = (p < 0.05)
        s[1::2, :] = False
        s[:, 1::2] = False
        ax.scatter(xx[s], yy[s], s=1, c="k", **kw)
    if proj:
        ax.coastlines(lw=0.5)
    for b, c in boxes:
        ax.add_patch(plt.Rectangle((b[2], b[0]), b[3] - b[2], b[1] - b[0], fill=False, ec=c, lw=1.5, **kw))
    ax.set_title(title, fontsize=10)
    plt.colorbar(m, ax=ax, shrink=0.8, label=label)


def save(fig, name):
    fig.savefig(path("figures", name), dpi=200, bbox_inches="tight")
    plt.close(fig)
    print("saved", name)

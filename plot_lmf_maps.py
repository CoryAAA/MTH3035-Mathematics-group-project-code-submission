"""
STEP C: maps of the LMF for each period and the change between them.

Uses copula_results_cells.csv (from copula_lmf.R) if it exists, otherwise
lmf_cells_empirical.csv (from lmf_empirical.py).  Run:  python3 plot_lmf_maps.py
Output: lmf_maps.png
"""
import os
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.colors import TwoSlopeNorm

if os.path.exists("copula_results_cells.csv"):
    df, source = pd.read_csv("copula_results_cells.csv"), "copula"
else:
    df = pd.read_csv("lmf_cells_empirical.csv")
    df, source = df[df["threshold_mode"] == "period"], "counting (noisy)"
print("Using", source, "results")

def grid(period):
    return df[df["period"] == period].pivot(index="lat", columns="lon", values="lmf")

early, late = grid("1950-1987"), grid("1988-2026")
change = late - early

fig, axes = plt.subplots(1, 3, figsize=(16, 4.8))
norm = TwoSlopeNorm(vmin=0, vcenter=1, vmax=max(5, np.nanpercentile(late.values, 95)))
for ax, g, title in [(axes[0], early, "LMF 1950-1987"), (axes[1], late, "LMF 1988-2026")]:
    m = ax.pcolormesh(g.columns, g.index, g.values, cmap="RdBu_r", norm=norm, shading="auto")
    ax.set_title(title)
    plt.colorbar(m, ax=ax, shrink=0.8, label="LMF (1 = independent)")
lim = np.nanpercentile(np.abs(change.values), 95)
m = axes[2].pcolormesh(change.columns, change.index, change.values, cmap="PuOr_r",
                       vmin=-lim, vmax=lim, shading="auto")
axes[2].set_title("Change (1988-2026 minus 1950-1987)")
plt.colorbar(m, ax=axes[2], shrink=0.8, label="change in LMF")
for ax in axes:
    ax.set_xlabel("Longitude"); ax.set_ylabel("Latitude")
plt.suptitle(f"Likelihood multiplication factor for hot AND dry summers ({source})")
plt.tight_layout()
plt.savefig("lmf_maps.png", dpi=200)
plt.show()

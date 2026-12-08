# settings used by all the scripts
import os

FIRST_YEAR = 1950
LAST_YEAR = 2026
PERIODS = {"1950-1987": (1950, 1987), "1988-2026": (1988, 2026)}

# boxes (lat_min, lat_max, lon_min, lon_max)
STUDY_BOX = (36, 60, -10, 15)      # western europe, where we count hot/dry
WEST_BOX = (45, 65, -10, 15)       # blocking box 1
SCANDI_BOX = (55, 70, 0, 30)       # blocking box 2 (scandinavia)

CASE_YEARS = [1976, 2003, 2018, 2022]

HOT = 0.9
DRY = 0.1
MAJOR = 0.1        # top 10% of summers = major
N_PERM = 10000
N_PERM_MAP = 1000

FOLDER = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(FOLDER, "outputs")
for sub in ["data", "tables", "figures"]:
    os.makedirs(os.path.join(OUT, sub), exist_ok=True)

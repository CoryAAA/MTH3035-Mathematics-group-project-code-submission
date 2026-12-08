# runs every step in order, stops if one fails
import subprocess
import sys
import os

here = os.path.dirname(os.path.abspath(__file__))
steps = ["01_load_data.py", "02_blocking.py", "03_ridge.py", "04_nao.py", "05_compound.py",
         "06_stats.py", "07_figures.py", "08_more_figures.py", "09_extra_checks.py"]
if len(sys.argv) > 1:          # e.g. python3 run_all.py 2  -> start from step 2
    steps = steps[int(sys.argv[1]) - 1:]
for s in steps:
    print("\n==========", s, "==========")
    r = subprocess.run([sys.executable, os.path.join(here, s)], cwd=here)
    if r.returncode != 0:
        print("\nstopped at", s)
        sys.exit(1)
print("\nall done - figures in outputs/figures, numbers in outputs/tables/SUMMARY.txt")

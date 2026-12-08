# step 4: summer NAO from NOAA CPC (needs internet)
import urllib.request
from tools import *

url = "https://www.cpc.ncep.noaa.gov/products/precip/CWlink/pna/norm.nao.monthly.b5001.current.ascii"
f = path("data", "nao_monthly.txt")
urllib.request.urlretrieve(url, f)

nao = pd.read_csv(f, sep=r"\s+", header=None, names=["year", "month", "nao"])
nao = nao[nao.month.isin([6, 7, 8])]
summer = nao.groupby("year").nao.mean()
counts = nao.groupby("year").nao.count()
summer = summer[counts == 3].loc[FIRST_YEAR:LAST_YEAR]
summer.round(3).to_frame().to_csv(path("tables", "nao_summer.csv"))
print(summer.round(2).to_string())

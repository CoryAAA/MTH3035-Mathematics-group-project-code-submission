import pandas as pd

df_berlin = pd.read_csv('Data by Location/berlin_combined.csv')
df_bourges = pd.read_csv('Data by Location/bourges_combined.csv')
df_brussels = pd.read_csv('Data by Location/brussels_combined.csv')
df_exeter = pd.read_csv('Data by Location/exeter_combined.csv')
df_malaga = pd.read_csv('Data by Location/malaga_combined.csv')
df_szeged = pd.read_csv('Data by Location/szeged_combined.csv')

locations = {
    'Berlin': df_berlin,
    'Bourges': df_bourges,
    'Brussels': df_brussels,
    'Exeter': df_exeter,
    'Malaga': df_malaga,
    'Szeged': df_szeged
}

for name, df in locations.items():
    pearson = df['tp'].corr(df['t2m'], method='pearson')
    print(f"{name} Combined Pearson Correlation: {pearson:.4f}")


df_berlin_old = pd.read_csv('Data by Location/berlin_old.csv')
df_bourges_old = pd.read_csv('Data by Location/bourges_old.csv')
df_brussels_old = pd.read_csv('Data by Location/brussels_old.csv')
df_exeter_old = pd.read_csv('Data by Location/exeter_old.csv')
df_malaga_old = pd.read_csv('Data by Location/malaga_old.csv')
df_szeged_old = pd.read_csv('Data by Location/szeged_old.csv')

locations_old = {
    'Berlin': df_berlin_old,
    'Bourges': df_bourges_old,
    'Brussels': df_brussels_old,
    'Exeter': df_exeter_old,
    'Malaga': df_malaga_old,
    'Szeged': df_szeged_old
}

print()
for name, df in locations_old.items():
    pearson = df['tp'].corr(df['t2m'], method='pearson')
    print(f"{name} Old Pearson Correlation: {pearson:.4f}")

df_berlin_new = pd.read_csv('Data by Location/berlin_new.csv')
df_bourges_new = pd.read_csv('Data by Location/bourges_new.csv')
df_brussels_new = pd.read_csv('Data by Location/brussels_new.csv')
df_exeter_new = pd.read_csv('Data by Location/exeter_new.csv')
df_malaga_new = pd.read_csv('Data by Location/malaga_new.csv')
df_szeged_new = pd.read_csv('Data by Location/szeged_new.csv')

locations_new = {
    'Berlin': df_berlin_new,
    'Bourges': df_bourges_new,
    'Brussels': df_brussels_new,
    'Exeter': df_exeter_new,
    'Malaga': df_malaga_new,
    'Szeged': df_szeged_new
}

print()
for name, df in locations_new.items():
    pearson = df['tp'].corr(df['t2m'], method='pearson')
    print(f"{name} New Pearson Correlation: {pearson:.4f}")
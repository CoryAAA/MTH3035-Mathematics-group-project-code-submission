import pandas as pd

df_berlin = pd.read_csv('Data by Location/berlin_combined.csv')
df_bourges = pd.read_csv('Data by Location/bourges_combined.csv')
df_brussels = pd.read_csv('Data by Location/brussels_combined.csv')
df_exeter = pd.read_csv('Data by Location/exeter_combined.csv')
df_malaga = pd.read_csv('Data by Location/malaga_combined.csv')
df_szeged = pd.read_csv('Data by Location/szeged_combined.csv')


# berlin
spearman_berlin = df_berlin['tp'].corr(df_berlin['t2m'],
                              method='spearman')

print("Berlin Spearman Correlation:", spearman_berlin)


# bourges
spearman_bourges = df_bourges['tp'].corr(df_bourges['t2m'],
                              method='spearman')

print("Bourges Spearman Correlation:", spearman_bourges)


# brussels
spearman_brussels = df_brussels['tp'].corr(df_brussels['t2m'],
                              method='spearman')

print("Brussels Spearman Correlation:", spearman_brussels)


# exeter
spearman_exeter = df_exeter['tp'].corr(df_exeter['t2m'],
                              method='spearman')

print("Exeter Spearman Correlation:", spearman_exeter)


# malaga
spearman_malaga = df_malaga['tp'].corr(df_malaga['t2m'],
                              method='spearman')

print("Malaga Spearman Correlation:", spearman_malaga)


# szeged
spearman_szeged = df_szeged['tp'].corr(df_szeged['t2m'],
                              method='spearman')

print("Szeged Spearman Correlation:", spearman_szeged)
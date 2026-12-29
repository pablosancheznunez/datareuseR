import json,sys
exec(open('tools_score.py',encoding='utf-8').read().split('B={"dr_read"')[0])
K={}
for f in sorted(x for x in os.listdir(F) if x.endswith(".csv")):
    T=truth(F+"/"+f)
    if T: K[f]=dict(sep=T["sep"],enc=T["enc"].replace("Windows-1252","windows-1252"),dec="," if T["dec"] else ".")
json.dump(K,open("known.json","w")); print(len(K))

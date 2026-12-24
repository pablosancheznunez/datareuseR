# Independent reading (csv, json, openpyxl) compared cell by cell with dr_read().
import csv,json,io,sys,zipfile,re,datetime,collections,os,unicodedata,multiprocessing as mp
csv.field_size_limit(10**9)
CODES={"","n.d.","n.d","nd","n/d","s/d","n.a.","na","n/a","-","--",".","..","...","nan","none","null"}
def norm(s):
    s="".join(c for c in unicodedata.normalize("NFKD",re.sub(r"\baño","anio",str(s).lower()).translate(str.maketrans("łđøı","ldoi")).replace("ß","ss")) if not unicodedata.combining(c))
    return re.sub(r"^x(?=\d)","",re.sub(r"[\W_]","",s))
def text(b):
    if b[:2]==b"\xff\xfe": return b[2:].decode("utf-16le")
    for e in("utf-8-sig","cp1252","latin1"):
        try: return b.decode(e)
        except UnicodeDecodeError: pass
def grid_csv(b):
    t=text(b); best=None
    for s in ",;\t|":
        g=[r for r in csv.reader(io.StringIO(t,newline=""),delimiter=s)]
        w=collections.Counter(len(r) for r in g if any(c.strip() for c in r)); m,c=w.most_common(1)[0]
        k=(m>1, c/sum(w.values())>.5, m)
        if best is None or k>best[0]: best=(k,g)
    return best[1]
def grid_x(b,names):
    import openpyxl,warnings; warnings.simplefilter("ignore")
    wb=openpyxl.load_workbook(io.BytesIO(b),data_only=True)
    for ws in wb.worksheets:
        g=[list(r) for r in ws.iter_rows(values_only=True)] if hasattr(ws,"iter_rows") else []
        if sum(sum(c is not None for c in r)>1 for r in g)>1: return g
    return g
def recs(j):
    if isinstance(j,dict) and "features" in j:
        out=[]
        for f in j["features"]:
            r=dict(f.get("properties") or {}); r={**({"id":f["id"]} if "id" in f else {}),**({"geometry_name":f["geometry_name"]} if "geometry_name" in f else {}),**{("id_1" if k=="id" and "id" in f else k):v for k,v in r.items()}}; g=f.get("geometry") or {}
            if g.get("type")=="Point": r["longitude"],r["latitude"]=g["coordinates"][:2]
            out.append(r)
        return out
    return j if isinstance(j,list) else None
def same(raw,val,typ):
    """'' if equal, else kind of difference; 'eu'/'en' when a mark was interpreted"""
    if isinstance(raw,bool): return "" if val is not None and str(val).upper()==str(raw).upper() else "bool"
    if isinstance(raw,(datetime.datetime,datetime.date)): return "" if val and str(val)[:10]==raw.isoformat()[:10] else "date"
    if isinstance(raw,datetime.time): return "" if val else "time"
    if isinstance(raw,(int,float)):
        if val is None: return "lost"
        try: return "" if abs(float(val)-raw)<=1e-12*max(1,abs(raw)) else "number"
        except ValueError: return "number"
    r="" if raw is None else re.sub(r"[ \t\r\n\xa0]+"," ",str(raw)).strip()
    if val is None: return "" if r.lower() in CODES else "lost"
    v=re.sub(r"[ \t\r\n\xa0]+"," ",str(val)).strip()
    if r==v: return "point3" if typ=="numeric" and re.search(r"^-?\d{1,3}\.\d{3}$",r) else ""
    if typ=="numeric":
        s=re.sub(r"[ \xa0\u202f%€]","",r)
        try:
            if float(s)==float(v): return "" if not re.search(r"\.\d{3}$",s) else "point3"
        except ValueError: pass
        for k,q in(("eu",s.replace(".","").replace(",",".")),("en",s.replace(",",""))):
            try:
                if abs(float(q)-float(v))<1e-9*max(1,abs(float(v))): return k
            except ValueError: pass
        return "number"
    if typ=="Date":
        for f in("%Y-%m-%d","%Y/%m/%d","%d/%m/%Y","%d-%m-%Y","%d.%m.%Y"):
            for q in(r,r[:10]):
                try:
                    if datetime.datetime.strptime(q,f).date().isoformat()==v: return "date-dmy" if f[1]=="d" else ""
                except ValueError: pass
        return "date"
    return "text"
def one(p):
    try:
        d=json.load(open("out/"+p+".tsv",encoding="utf-8")); b=open("files/"+p,"rb").read(); kind=p.rsplit(".",1)[1]
        if b[:4]==b"PK\3\4":
            z=zipfile.ZipFile(io.BytesIO(b)); n=z.namelist()
            if not any(x.startswith("xl/") for x in n):
                for e in("csv","tsv","xlsx","geojson","json"):
                    c=[i for i in z.infolist() if i.filename.lower().endswith("."+e)]
                    if c: b=z.read(max(c,key=lambda i:i.file_size)); kind=e; break
            else: kind="xlsx"
        if kind in("geojson","json"):
            R=recs(json.loads(text(b)))
            if R is None: return p,"skip-json",{}
            keys=list(dict.fromkeys(k for r in R for k in r if not all(isinstance(q.get(k),(dict,list,type(None))) for q in R))); g=[keys]+[[None if isinstance(r.get(k),(dict,list)) else r.get(k) for k in keys] for r in R]
        else: g=grid_x(b,d["names"]) if kind=="xlsx" else grid_csv(b)
        g=[r for r in g if any(c is not None and str(c).strip() for c in r)]
        nm=[norm(x) for x in d["names"]]; nb=[norm(re.sub(r'_\d+$','',x)) for x in d['names']]; h=max(range(min(60,len(g))),key=lambda i:sum(norm(a)==b for a,b in zip([c for c in g[i] if c not in(None,'')],[b for b in nb if not b.startswith('column')]))+len(set(map(norm,filter(None,g[i])))&set(nb))*1e-3-i*1e-6)
        H=[norm(x) if x is not None else "" for x in g[h]]; body=g[h+1:]; n=len(d["cols"][0]); used=set(); D=collections.defaultdict(list)
        info=dict(rows=n,raw=len(body),header=h,cols=len(nm),rawcols=len(H),cells=0)
        for j,x in enumerate(nm):
            c=[i for i,y in enumerate(H) if y==x and i not in used] or [i for i,y in enumerate(H) if y and re.sub(r'_\d+$','',d['names'][j])!=d['names'][j] and norm(re.sub(r'_\d+$','',d['names'][j]))==y and i not in used] or [i for i,y in enumerate(H) if y and x=="x"+y and i not in used]
            if not c and re.match(r"column\d+$",x): c=[int(x[6:])-1]
            if not c: D["nocol"].append((d["names"][j],"","")); continue
            c=c[0]; used.add(c)
            q=[str(r[c]).strip() for r in body if c<len(r) and isinstance(r[c],str) and re.search(r'[.,]',r[c])]
            if d['types'][j]=='numeric' and q and all(re.match(r'^-?\d{1,3}[.,]\d{3}$',z) for z in q): D['inferred'].append((d['names'][j],q[0],str(next((v for v in d['cols'][j] if v and '.' in v),d['cols'][j][0]))))
            for i in range(min(n,len(body))):
                r=body[i][c] if c<len(body[i]) else None; info["cells"]+=1
                k=same(r,d["cols"][j][i],d["types"][j])
                if k: D[k].append((d["names"][j],str(r)[:40],str(d["cols"][j][i])[:40]))
        dropped=[H[i] for i in range(len(H)) if i not in used and any(i<len(r) and r[i] is not None and str(r[i]).strip() and str(r[i]).strip().lower() not in CODES for r in body)]
        if dropped: D["droppedcol"]=[(x,"","") for x in dropped]
        if n!=len(body): info["tail"]=[[str(c)[:30] for c in r if c not in(None,"")][:4] for r in body[n:n+3]]
        return p,info,{k:(len(v),len({x[0] for x in v}),[v[0],v[len(v)//2],v[-1]]) for k,v in D.items()}
    except Exception as e: return p,"ERR "+repr(e)[:150],{}
if __name__=="__main__":
    F=sorted(x[:-4] for x in os.listdir("../val/out") if x.endswith(".tsv"))
    with mp.Pool(6) as P: R=P.map(one,F,chunksize=1)
    json.dump(R,open("results.json","w")); T=collections.Counter(); cells=0
    for p,i,D in R:
        if isinstance(i,str): print("!!",p,i); continue
        cells+=i["cells"]
        for k,v in D.items(): T[k]+=v[0]
        odd={k:v for k,v in D.items() if k not in("inferred","eu","en","point3","date-dmy")}
        if odd or i["rows"]!=i["raw"] : print("#",p,{k:v for k,v in i.items() if k!="cells"}); [print("    ",k,*v) for k,v in odd.items()]
    print("--- marks decided by the file")
    for p,i,D in R:
        for k in("inferred",):
            if k in D: print(p,k,D[k][:2],[x[1:] for x in D[k][2]])
    print(len(F),"files",cells,"cells",dict(T))

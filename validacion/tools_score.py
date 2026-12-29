# Compares what each tool gives with an independent reading made here with the csv module.
import csv,json,io,os,re,sys,collections,statistics as st,unicodedata
csv.field_size_limit(10**8)
F=sys.argv[1]; MISS={"","n.d.","n.d","nd","n/d","s/d","n.a.","na","n/a","-","--",".","..","...","nan","none","null"}
EU=re.compile(r"^-?(\d{1,3}(\.\d{3})+|\d+)(,\d+)?$"); EN=re.compile(r"^-?(\d{1,3}(,\d{3})+|\d+)(\.\d+)?$")
OLD={**dict.fromkeys("cz sk pl hr si ro hu".split(),"cp1250"),"gr":"cp1253","bg":"cp1251",**dict.fromkeys("lt lv ee".split(),"cp1257")}
def text(b,country=""):
    if b[:2]==b"\xff\xfe": return b[2:].decode("utf-16le"),"UTF-16"
    try: return b.decode("utf-8-sig"),"UTF-8"
    except UnicodeDecodeError: pass
    if country in OLD:
        try: return b.decode(OLD[country]),"Windows-"+OLD[country][2:]
        except UnicodeDecodeError: pass
    try: return b.decode("cp1252"),"Windows-1252"
    except UnicodeDecodeError: return b.decode("latin1"),"Windows-1252"
def grid(t):
    best=None
    for s in ",;\t|":
        g=[r for r in csv.reader(io.StringIO(t,newline=""),delimiter=s)]
        w=collections.Counter(len(r) for r in g if any(c.strip() for c in r)); m,c=w.most_common(1)[0]
        k=(m>1,c/sum(w.values())>.5,m)
        if best is None or k>best[0]: best=(k,g,s)
    return best[1],best[2]
sp=lambda x:re.sub(r"\s+"," ",str(x)).strip()
key=lambda x:re.sub(r"[\W_]","","".join(c for c in unicodedata.normalize("NFKD",str(x).lower().replace("ß","ss").translate(str.maketrans("łđøıæœ","ldoiao"))) if not unicodedata.combining(c)))
def truth(p):
    b=open(p,"rb").read()
    if not b.strip() or b[:4]==b"PK\3\4" or b[:2]==b"\x1f\x8b" or re.match(rb"\s*(\xef\xbb\xbf)?\s*[<{\[]",b): return None
    t,enc=text(b,re.split(r"[_.]",os.path.basename(p))[-2]); g,s=grid(t); g=[[sp(c) for c in r] for r in g if any(c.strip() for c in r)]
    if len(g)<2: return None
    n=[sum(c!="" for c in r) for r in g]; med=st.median(n)
    if med<2 and max(n)<2: return None
    h=next(i for i,x in enumerate(n) if x>=.8*med); body=g[h+1:]
    if not body: return None
    w=max(map(len,g)); body=[r+[""]*(w-len(r)) for r in body]; H=g[h]+[""]*(w-len(g[h]))
    last=len(body)
    while last>1 and med>2 and sum(c!="" for c in body[last-1])<=1: last-=1
    tot=1 if re.match(r"^(total|totales|totals|totale|suma|summe|gesamt|insgesamt|totalt)\b",body[last-1][0].lower()) else 0
    core=body[:last-tot]
    use=[j for j in range(w) if any(r[j] for r in body)]
    cols=[]
    for j in use:
        v=[r[j] for r in core]; ok=[x for x in v if x.lower() not in MISS]
        q=[re.sub(r"(?<=\d)[ \u00a0\u202f](?=\d{3}(\D|$))","",x) for x in ok]
        num=bool(q) and (all(EU.match(x) for x in q) or all(EN.match(x) for x in q))
        code=num and any(re.match(r"^-?0\d",x) or re.match(r"^-?\d{16,}$",x) for x in q)
        eu=num and all(EU.match(x) for x in q) and not any(re.match(r"^-?0\d*\.",x) for x in q); en=num and all(EN.match(x) for x in q) and not any(re.match(r"^-?0\d*,",x) for x in q)
        mark=None if not num else "none" if not any(re.search("[.,]",x) for x in q) else "?" if eu and en else "," if eu else "." if en else "x"
        cols.append(dict(name=H[j],v=v,kind="code" if code else "num" if num and mark not in("?","x") else "doubt" if num else "text",mark=mark))
    return dict(enc=enc,sep=s,above=h,below=len(body)-len(core),cols=cols,core=len(core),all=len(body),dec=any(c["mark"]=="," and c["kind"]=="num" for c in cols))
def value(x,m):
    x=re.sub(r"[ \u00a0\u202f]","",x); return float(x.replace(".","").replace(",",".") if m=="," else x.replace(",",""))
def score(T,o):
    r=collections.OrderedDict(opens=0,rows=0,names=0,numbers=0,wrong=0,codes=0,letters=0)
    if "error" in o: return r
    r["opens"]=1; r["rows"]=int(T["core"]<=o["rows"]<=T["all"]+0)
    L=lambda x:x if isinstance(x,list) else [x]
    names,cols,types=L(o["names"]),[L(c) for c in o["cols"]],L(o["types"])
    k=[re.sub("^x(?=\\d)","",key(x)) for x in names]; want=[key(c["name"]) for c in T["cols"]]
    if len(k)>len(want): # a time of day in a column of its own is not a fault
        keep=[i for i,x in enumerate(names) if not(str(x).endswith("_time") and str(x)[:-5] in names and key(x) not in want)]
        k,cols,types,names=[k[i] for i in keep],[cols[i] for i in keep],[types[i] for i in keep],[names[i] for i in keep]
    k=[x.replace("anio","ano") for x in k]; want=[re.sub("^x(?=\\d)","",x) for x in want]
    r["names"]=int(len(k)==len(want) and all(a==b or a=="x"+b or not b or a.startswith(b) for a,b in zip(k,want)))
    if not(len(k)==len(want)) or not r["rows"]: return r
    bad=wrong=code=let=0
    for c,x,t in zip(T["cols"],cols,types):
        v=c["v"][:2000]; num=t in("numeric","integer","integer64")
        pairs=[(a,b) for a,b in zip(v,x) if a.lower() not in MISS]
        if c["kind"]=="num":
            if not num: bad+=1
            else:
                e=any(b is None or abs(float(b)-value(a,c["mark"]))>1e-9*max(1,abs(value(a,c["mark"]))) for a,b in pairs)
                bad+=e; wrong+=e
        elif c["kind"]=="code": code+=any(b is None or sp(b)!=a for a,b in pairs)
        elif c["kind"]=="text" and t=="character": let+=any(b is not None and re.sub(r"\s","",sp(b))!=re.sub(r"\s","",a) and ("\ufffd" in b or not b.isascii() or "<" in b) and re.sub('"',"",sp(b))!=re.sub('"',"",a) for a,b in pairs)
    r["numbers"]=int(bad==0); r["wrong"]=int(wrong>0); r["codes"]=int(code==0); r["letters"]=int(let==0 and "\ufffd" not in "".join(map(str,names)))
    return r
B={"dr_read":["dr_read"],"read.csv":["read.csv","read.csv2"],"readr":["read_delim","read_delim_eu"],"fread":["fread"]}
if len(sys.argv)>2: B={"dr_read":["dr_read"],"read.csv":["expert_read.csv"],"readr":["expert_read_delim"],"fread":["expert_fread"]}
good=lambda r:int(all(r[k] for k in("opens","rows","names","numbers","codes","letters")))
tot={b:collections.Counter() for b in B}; feat=collections.defaultdict(lambda:collections.Counter()); n=0; fails=collections.defaultdict(list); why=[]; secs=collections.Counter()
rowsout=[]
for f in sorted(x for x in os.listdir(F) if x.endswith(".csv")):
    T=truth(F+"/"+f)
    if not T: why.append(f); continue
    n+=1; tags=[t for t,c in(("European decimals",T["dec"]),("not UTF-8",T["enc"]!="UTF-8"),("text above",T["above"]>0),("notes or totals below",T["below"]>0),("codes with zeros",any(c["kind"]=="code" for c in T["cols"]))) if c] or ["none of these"]
    for t in tags: feat[t]["files"]+=1
    line=[f]
    for b,al in B.items():
        R=[score(T,json.load(open(f"out2/{f}.{a}.json",encoding="utf-8"))) for a in al]; r=max(R,key=lambda r:(good(r),sum(v for k,v in r.items() if k!="wrong")-r["wrong"]))
        secs[b]+=json.load(open(f"out2/{f}.{al[0]}.json",encoding="utf-8"))["secs"]
        g=good(r); tot[b]["good"]+=g; line.append(g)
        for k,v in r.items(): tot[b][k]+=v
        for t in tags: feat[t][b]+=g
        if not g: fails[b].append((f,"".join(k[0:3]+" " for k in("opens","rows","names","numbers","codes","letters") if not r[k]).strip()+(" WRONG" if r["wrong"] else "")))
    rowsout.append(line)
print(n,"files; without a table:",why)
for b in B: print(f"{b:9}",dict(tot[b]),round(secs[b],1),"s")
for t,c in feat.items(): print(f"{t:24}",dict(c))
print("dr_read fails:");[print("  ",*x) for x in fails["dr_read"]]
print("fread wins:",[l[0] for l in rowsout if l[4] and not l[1]],"readr wins",[l[0] for l in rowsout if l[3] and not l[1]],"base wins",[l[0] for l in rowsout if l[2] and not l[1]])
w=csv.writer(open("tools_result_expert.csv" if len(sys.argv)>2 else "tools_result.csv","w",newline="",encoding="utf-8"),lineterminator="\n"); w.writerow(["file",*B]); w.writerows(rowsout)

import requests, re
H={"User-Agent":"Mozilla/5.0","Accept":"application/json"}
out=[]
for page in range(0,8):
    u=f"https://datos.gob.es/apidata/catalog/dataset/publisher/E05072501.json?_pageSize=50&_page={page}"
    r=requests.get(u,headers=H,timeout=60)
    if r.status_code!=200: break
    items=r.json().get("result",{}).get("items",[])
    if not items: break
    for it in items:
        t=it.get("title"); t=t if isinstance(t,str) else (t[0].get("_value") if isinstance(t,list) and t and isinstance(t[0],dict) else str(t))
        dist=it.get("distribution",[]); dist=dist if isinstance(dist,list) else [dist]
        urls=[d.get("accessURL") for d in dist if isinstance(d,dict)]
        out.append((t,urls))
print("TOTAL", len(out))
for t,u in out:
    if re.search(r"(?i)extranj|nacionalidad|pa[ií]s", t or ""): print(t, "|", u)
for t,us in out:
    if not re.search(r"(?i)extranj|nacionalidad", t or ""): continue
    for u in us:
        if not u or "PXWeb/sq" not in u: continue
        try:
            r=requests.get(u,headers={"User-Agent":"Mozilla/5.0"},timeout=180); txt=r.content.decode("latin-1").splitlines()
            per=[l.split(";")[0] for l in txt[3:] if l.startswith('"')]
            print("==", t, "|", u, "| líneas", len(txt), "| periodos", per[:1], per[-1:])
            cols=txt[2].split(";") if len(txt)>2 else []
            print("   ncols", len(cols), "| ", ";".join(cols[:14])[:900])
            terr=sorted(set(l.split(";")[1] for l in txt[3:] if l.count(";")>1)); print("   territorios", len(terr), terr[:4])
        except Exception as e: print("ERR", u, e)

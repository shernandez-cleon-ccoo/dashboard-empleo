import requests
H={"User-Agent":"Mozilla/5.0"}
for k,u in [("pais_edad_media","3ca8e0cd-0e6e-496a-a435-3e8817d301f2"),("pais_reg_media","af1913af-e475-4307-84c4-fbd228d2fc07")]:
    txt=requests.get("https://w6.seg-social.es/PXWeb/sq/"+u,headers=H,timeout=180).content.decode("latin-1").splitlines()
    print("=====",k, len(txt)); print("\n".join(txt[:2]))
    for i,c in enumerate(txt[2].split(";")): print(i,c)
    rows=[l for l in txt[3:] if l.startswith('"')]
    print("primero", rows[0][:120]); last=rows[-1].split(";")[0]
    tot=0; n=0
    for l in rows:
        if not l.startswith(last): continue
        p=l.split(";"); n+=1
        if any(s in p[1] for s in ['"TOTAL"','724.','642.','504.','170.','953','EXTRANJ']): print(l[:300])
    print("paises en último periodo", n)

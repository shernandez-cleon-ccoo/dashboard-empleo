import requests
H={"User-Agent":"Mozilla/5.0"}
for k,u in [("ext","77a80e0a-606a-41c1-90a8-8a1c2bbf44d6"),("pais_edad","d805b989-6e56-4cd5-84d0-551678988762")]:
    txt=requests.get("https://w6.seg-social.es/PXWeb/sq/"+u,headers=H,timeout=180).content.decode("latin-1").splitlines()
    print("=====",k); print("\n".join(txt[:2]))
    for i,c in enumerate(txt[2].split(";")): print(i,c)
    last=[l for l in txt[3:] if l.startswith('"')][-1].split(";")[0]
    for l in txt[3:]:
        if l.startswith(last) and (k=="ext" and ('"47.' in l or '"28.' in l) or k!="ext" and any(s in l for s in ['"TOTAL"','724.','642.','504.','170.','"953'])): print(l[:400])

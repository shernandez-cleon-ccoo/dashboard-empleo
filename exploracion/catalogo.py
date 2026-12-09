import requests, re, html
H={"User-Agent":"Mozilla/5.0"}
base="https://www.seg-social.es"
vistos=set(); cola=[base+"/wps/portal/wss/internet/EstadisticasPresupuestosEstudios/Estadisticas"]
hallado=[]
while cola and len(vistos)<250:
    u=cola.pop(0)
    if u in vistos: continue
    vistos.add(u)
    try: t=requests.get(u,headers=H,timeout=60).text
    except Exception as e: print("ERR",u,e); continue
    tit=re.findall(r"<title>(.*?)</title>",t,re.S)
    for l in re.findall(r'href="([^"]+)"',t):
        l=html.unescape(l)
        if re.search(r"(?i)altas\+y\+bajas|altas%20y%20bajas|altas-y-bajas|altas_y_bajas|Afiliados-altas",l): hallado.append((u,l))
        if "/Estadisticas" in l and "#" not in l and "EstadisticasPresupuestosEstudios" in l:
            ll=l if l.startswith("http") else base+l
            ll=ll.split("?")[0]
            if ll not in vistos: cola.append(ll)
print("visitadas",len(vistos))
for u in sorted(vistos): print("  ",u[-60:])
for u,l in hallado: print("PAGINA",u,"\n   ",l[:250])

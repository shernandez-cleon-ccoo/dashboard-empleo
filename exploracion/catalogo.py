import requests, re, io
H={"User-Agent":"Mozilla/5.0"}
base="https://www.seg-social.es"
raiz=base+"/wps/portal/wss/internet/EstadisticasPresupuestosEstudios/Estadisticas/EST8/EST10/EST290/"
for k in ["","EST291","EST292","EST293","EST294","EST295","EST296","EST297","EST298","EST299"]:
    try:
        r=requests.get(raiz+k,headers=H,timeout=60); t=r.text
        tit=re.findall(r"<title>(.*?)</title>",t,re.S)
        xl=[l for l in re.findall(r'href="([^"]+)"',t) if re.search(r"(?i)alta|baja",l)]
        print("==",k,r.status_code,tit[:1],len(t)); [print("   ",l[:220]) for l in xl[:12]]
    except Exception as e: print("ERR",k,e)

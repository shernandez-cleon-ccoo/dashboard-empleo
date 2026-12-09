import requests, re, io, openpyxl
H={"User-Agent":"Mozilla/5.0"}
base="https://www.seg-social.es"
pag=base+"/wps/portal/wss/internet/EstadisticasPresupuestosEstudios/Estadisticas/EST8/EST10/EST290/EST292"
html=requests.get(pag,headers=H,timeout=90).text
links=re.findall(r'href="([^"]+\.xlsx?[^"]*)"',html)
print("enlaces",len(links)); [print(l[:200]) for l in links[:8]]
u=links[0]; u=u if u.startswith("http") else base+u
wb=openpyxl.load_workbook(io.BytesIO(requests.get(u,headers=H,timeout=180).content),read_only=True)
for ws in wb.worksheets:
    filas=[]
    for r in ws.iter_rows(max_row=12,values_only=True):
        t=" | ".join(str(c) for c in r if c not in (None,""))
        if t: filas.append(t[:160])
    print("== HOJA",ws.title); [print("   ",f) for f in filas[:7]]

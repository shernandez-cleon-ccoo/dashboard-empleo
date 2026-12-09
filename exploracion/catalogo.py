import requests, re, html, io, xlrd
H={"User-Agent":"Mozilla/5.0"}
base="https://www.seg-social.es"
t=requests.get(base+"/wps/portal/wss/internet/EstadisticasPresupuestosEstudios/Estadisticas/EST8/EST11/2851",headers=H,timeout=60).text
tit=re.findall(r"<h1[^>]*>(.*?)</h1>|<title>(.*?)</title>",t,re.S); print(tit[:3])
for m in re.finditer(r'href="([^"]+\.xlsx?[^"]*)"[^>]*>(.*?)</a>',t,re.S): print("LINK", html.unescape(m.group(2)).strip()[:80], "|", m.group(1)[:110])
l=[html.unescape(x) for x in re.findall(r'href="([^"]+Afiliados-altas[^"]+)"',t)][0]
b=requests.get(base+l.split("&CONVERT")[0],headers=H,timeout=120).content
wb=xlrd.open_workbook(file_contents=b)
print("HOJAS", wb.sheet_names())
sh=wb.sheet_by_index(wb.nsheets-1); print("ULTIMA", sh.name, sh.nrows, sh.ncols)
for r in range(min(sh.nrows,70)):
    v=[str(c.value).strip() for c in sh.row(r)]
    if any(v): print(r, " | ".join(v)[:230])

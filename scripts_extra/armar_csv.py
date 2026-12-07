import csv
def dm(s):
    # "21 40 N" -> decimal
    d,m,h=s.split(); v=int(d)+int(m)/60
    return round(-v if h in "SW" else v,4)
A="Adam_Garcia_2003"; T="Timm_et_al_1997"
rows=[]
def add(fuente,lugar,lat,lon,tipo,anio="",edad="",emin="",emax="",inc=5,notas=""):
    rows.append(dict(fuente=fuente,id="",lon=dm(lon),lat=dm(lat),tipo=tipo,anio=anio,edad_ap=edad,
        edad_min_ap=emin,edad_max_ap=emax,incertidumbre_km=inc,notas=f"{lugar}. {notas}".strip()))
H="historico"; R="arqueologico"; D="dudoso"; P="toponimo"
# --- Avistamientos y capturas (Apéndice 1, círculos negros) ---
add(A,"Guadeloupe (AF), mapa 1","16 15 N","61 35 W",H,1667,inc=20,notas="ca. 1667: >=20 focas observadas, muchas muertas")
add(A,"Klein Curacao (AN), mapa 2","12 00 N","68 39 W",H,1635,notas="<1635 (noviembre): número desconocido muertas")
add(A,"Klein Curacao (AN), mapa 2","12 00 N","68 39 W",H,1643,notas="ca. 1643 (16 feb): número desconocido muertas")
add(A,"Seal Cay, Ragged Island Range (BS), mapa 5","22 37 N","75 53 W",H,1836,notas="<=1836: <=500 observadas; también topónimo")
for lug,la,lo in [("Exuma Sound (BS), mapa 6","24 15 N","76 00 W"),("Cat Island (BS), mapa 7","24 27 N","75 07 W"),
                  ("Long Island (BS), mapa 8","23 15 N","75 07 W"),("Exuma Island (BS), mapa 9","24 15 N","76 30 W")]:
    add(A,lug,la,lo,H,1850,inc=20,notas="mediados de 1800 (año aproximado): número desconocido observadas; localidad general")
add(A,"Cay Sal Bank (BS), mapa 10","23 45 N","80 00 W",H,1868,inc=20,notas="1868-1869: número desconocido muertas")
add(A,"Isla de Providencia (CO), mapa 17","13 21 N","81 22 W",H,1948,notas="1948: número desconocido observadas")
add(A,"Banco de Serranilla (CO), mapa 18","15 50 N","79 50 W",H,1952,notas="<1952: pequeña colonia; último registro confiable")
add(A,"Puerto Limon (CR), mapa 19","10 00 N","83 02 W",H,1949,notas="1949 (abril): tres focas (Isla Uvita o Pájaros)")
add(A,"Arrecifes Viboras (CU), mapa 20","21 40 N","79 57 W",H,1520,notas="ca. 1520: muertas por náufragos")
add(A,"Isla de la Juventud (CU), mapa 21","22 08 N","82 29 W",H,1877,inc=20,notas="1877-1878 (invierno): muertas")
add(A,"La Habana (CU), mapa 22","23 08 N","82 22 W",H,1883,notas="1883: una o dos muertas")
add(A,"Baracoa (CU), mapa 23","20 21 N","74 30 W",H,1935,notas="década de 1930 (año aproximado): observadas")
add(A,"Santiago (CU), mapa 24","20 00 N","75 51 W",H,1935,notas="década de 1930 (año aproximado): observadas")
add(A,"Isla Alta Vela (DO), mapa 25","17 28 N","71 38 W",H,1494,notas="1494 (agosto): al menos ocho muertas (Colón)")
add(A,"Islas Barbareta (HN), mapa 27","16 24 N","86 08 W",H,1885,notas="1885: siete observadas")
add(A,"Isla Morat (HN), mapa 27","16 24 N","86 08 W",H,1885,notas="1885: tres observadas")
add(A,"Rosiland Bank (HN), mapa 28","16 30 N","86 30 W",H,1948,notas="1948: varias observadas")
for y,n in [(1843,"<1843: observadas, una capturada"),(1846,"1846 (primavera): cinco observadas, dos muertas"),
            (1850,"ca. 1850: numerosas"),(1939,"1939: una capturada"),(1950,"<1950 (23 mayo): se oyeron ladrar")]:
    add(A,"Pedro Cays (JM), mapa 33","17 00 N","77 50 W",H,y,notas=n)
add(A,"Savanna-la-Mar (JM), mapa 34","18 13 N","78 08 W",H,1945,notas="ca. 1945: una muerta")
add(A,"Drunken Man's Cay (JM), mapa 35","17 54 N","76 51 W",H,1949,notas="1949 (noviembre): dos observadas")
for y,n in [(1847,"ca. 1847: muertas por náufragos"),(1856,"1856: dos observadas, restos de muchas"),(1882,"ca. 1882: al menos dos muertas"),
            (1886,"1886 (verano y 1-4 dic): muchas observadas, 49 muertas"),(1897,"1897: ca. 30 observadas, dos capturadas"),
            (1899,"1899 (primavera): observadas"),(1900,"1900 (18-23 junio): ca. 75 observadas, >=35 muertas (Nelson y Goldman)"),
            (1909,"<1909: cuatro capturadas"),(1911,"1911 (enero): ca. 200 muertas"),(1915,"1915: seis capturadas"),
            (1948,"1948 (junio): cuatro observadas"),(1949,"1949: observadas")]:
    add(A,"Arrecife Triangulos (CAM), mapa 39","20 57 N","92 16 W",H,y,notas=n)
add(A,"Cayos Arcas (CAM), mapa 40","20 12 N","91 58 W",H,1950,notas="<1950: presencia")
add(A,"Campeche (CAM), mapa 41","19 51 N","90 32 W",H,1886,notas="1886 (29 nov): una capturada")
add(A,"Banco de Campeche (CAM), mapa 42","22 00 N","90 00 W",H,1887,inc=50,notas="1887 (11 mayo): dos capturadas; localidad general (banco)")
add(A,"Anina Islands (QRO), mapa 43","21 12 N","86 43 W",H,1878,notas="<1878: abundantes, dos muertas")
add(A,"Isla de Lobos (VER), mapa 46","21 27 N","97 13 W",H,1524,notas="1524: muertas por náufragos de Cortés (también Timm et al. 1997)")
for y,n in [(1675,"<=1675: muchas muertas"),(1877,"1877-1878 (invierno): muertas"),(1890,"<1890: presencia"),
            (1909,"<1909: cuatro capturadas (Triángulos o Alacrán)"),(1948,"<1948: observadas")]:
    add(A,"Arrecife Alacran (YUC), mapa 47","22 30 N","89 42 W",H,y,notas=n)
add(A,"Florida Keys (FL), mapa 53","24 40 N","81 35 W",H,1550,inc=20,notas="mediados de 1500 (año aproximado): muertas")
add(A,"Florida Keys (FL), mapa 53","24 40 N","81 35 W",H,1763,inc=20,notas="<1763: abundantes")
add(A,"Key West (FL), mapa 54","24 33 N","81 48 W",H,1906,notas="1906 (25 feb): una muerta")
add(A,"Key West (FL), mapa 54","24 33 N","81 48 W",H,1922,notas="1922 (15 marzo): una muerta")
for y,n in [(1513,"1513 (21 junio): 14 muertas (Ponce de León)"),(1742,"1742: muertas casi a diario por náufragos"),
            (1763,"<1763: muertas"),(1905,"1903-1908: varias observadas, dos capturadas")]:
    add(A,"Dry Tortugas (FL), mapa 55","24 40 N","82 51 W",H,y,notas=n)
add(A,"Cape Florida (FL), mapa 56","26 07 N","80 08 W",H,1875,notas="1875-1876: dos observadas")
add("McClenachan_Cooper_2008","Colonia Sur de Cuba (CU), tabla 1","19 54 N","77 12 W",H,1877,inc=20,notas="colonia (tipo de dato 3: grupos en tierra); última observación 1877; 5 observaciones")
add(T,"Isla Roatan (HN), Timm loc. 7","16 20 N","86 32 W",H,"",inc=20,notas="sin fecha ni coordenadas en el original; coordenadas aproximadas")
# --- Arqueológicos (círculos blancos); edades en años antes del presente ---
for lug,la,lo,a,b,n in [
 ("Sint Michiel, Curacao (AN), mapa 3","12 08 N","68 59 W",3790,3820,"Arcaico: falange"),
 ("Santa Barbara, Curacao (AN), mapa 3","12 04 N","68 50 W",400,1500,"Cerámico: cuboides y metatarso"),
 ("Golden Rock, Sint Eustatius (AN), mapa 4","17 30 N","62 58 W",1100,1400,"mandíbula"),
 ("Hickman's Shell Heap, Nevis (KN), mapa 38","17 10 N","62 34 W",2550,2550,"al menos dos focas"),
 ("Hickman's Site, Nevis (KN), mapa 38","17 10 N","62 34 W",1660,1660,"al menos una foca"),
 ("Caracoles, Ponce (PR), mapa 50","18 01 N","66 37 W",510,700,"premolar perforado, sitio taíno"),
 ("Stock Island (FL), mapa 54","24 34 N","81 44 W",250,800,"Glades II-III, sitio tequesta"),
 ("Long Bayou, St. Petersburg (FL), mapa 57","27 46 N","82 40 W",2800,4500,"conchero: maxilar"),
 ("Wightman, Sanibel (FL), mapa 59","26 26 N","82 07 W",1900,2300,""),
 ("Marco Island (FL), mapa 60","25 58 N","81 44 W",1500,2000,"Glades I: >=3 focas"),
 ("Granada, Miami (FL), mapa 61","25 46 N","80 11 W",500,2000,"Glades I-III: >=3 dientes"),
 ("Brickell Point, Miami Circle (FL), mapa 61","25 46 N","80 11 W",1250,2500,"Glades I-II: cuatro postcaninos"),
 ("Table Point, Cumberland Island (GA), mapa 63","30 52 N","81 27 W",1300,2600,"Deptford: escápula y húmero"),
 ("Cinnamon Bay, St. John (VG), mapa 68","18 21 N","64 45 W",510,1000,"incisivo perforado, sitio taíno")]:
    add(A,lug,la,lo,R,edad=round((a+b)/2),emin=a,emax=b,notas=n)
add(A,"South Indian Field, Melbourne (FL), mapa 58","28 05 N","80 36 W",R,edad=4000,notas="Período Orange, ca. 4000 AP: >=4 focas; sin intervalo de edad")
# --- Dudosos: posteriores a 1952, vagabundos o dientes posiblemente comerciados (no entran al modelo) ---
add(A,"Bahia de Amatique (BZ), mapa 15","15 55 N","88 45 W",D,1977,notas="<1977: avistamiento sin confirmar, posterior a 1952")
add(A,"Banco Chinchorro (QRO), mapa 44","18 35 N","87 22 W",D,1957,notas="ca. 1957 y <1977: sin confirmar, posteriores a 1952")
add(A,"Nuestra Senora del Espiritu Santo, Goliad (TX), mapa 64","28 40 N","97 23 W",D,1749,notas="cinco caninos; posible comercio (Raun 1964)")
add(A,"Rancho Diermo, Nueces (TX), mapa 65","27 50 N","97 29 W",D,edad=200,notas="un canino; posible comercio")
add(T,"Pensacola (FL), Timm loc. 15","30 24 N","87 13 W",D,notas="individuo vagabundo (Allen 1942); coordenadas aproximadas")
add(T,"Galveston (TX), Timm loc. 16","29 18 N","94 48 W",D,notas="vagabundo (Davis 1966); Adam y Garcia lo consideran dudoso")
add(T,"Point Isabel (TX), Timm loc. 17","26 04 N","97 13 W",D,notas="vagabundo (Davis 1966); Adam y Garcia lo consideran dudoso")
# --- Topónimos (triángulos): no entran al modelo; sirven para una validación independiente ---
for lug,la,lo in [("Seal Cay, Little Bahama Bank (BS)","27 16 N","78 22 W"),("Great Seal Cay (BS)","27 00 N","78 12 W"),
 ("Little Sale Cay (BS)","27 03 N","78 10 W"),("Lobos, North Cat Cay (BS)","25 33 N","79 18 W"),("Cay Lobos (BS)","22 24 N","77 32 W"),
 ("Seal Rock, Cay Sal Bank (BS)","23 45 N","80 00 W"),("Dog Rocks, Cay Sal Bank (BS)","24 02 N","80 03 W"),
 ("Seal Cays (BZ)","16 07 N","88 23 W"),("Seal Shoal (HN)","16 18 N","86 35 W"),("Seal Cays / Cayos Focas (HN)","15 55 N","83 15 W"),
 ("Puit Sale (HT)","18 11 N","73 04 W"),("Robe (HT)","18 27 N","72 33 W"),("Seal Rock, Pedro Cays (JM)","17 00 N","77 50 W"),
 ("Seals Cove (JM)","18 03 N","77 57 W"),("Cayo Lobos (QRO)","18 22 N","87 24 W"),("Cayo Foca (NI)","12 25 N","83 17 W"),
 ("Seal Rock (NI)","12 17 N","82 58 W"),("Cayo Lobo (PR)","18 20 N","65 22 W"),("Cayo Lobito (PR)","18 20 N","65 25 W"),
 ("Cayo Lobos (PR)","18 23 N","65 36 W"),("Cayes de Seal (TC)","21 10 N","71 38 W"),("Cerro El Lobo (VE)","10 25 N","68 05 W"),
 ("Isla Lobos (VE)","10 42 N","63 53 W"),("Little Seal Dogs (VG)","18 30 N","64 26 W"),("Seal Islands (VG)","18 16 N","63 08 W")]:
    add(A,lug,la,lo,P,notas="topónimo que sugiere presencia de focas")
# Correcciones de coordenadas verificadas por E. Ramírez-Chávez (dic 2026)
for r in rows:
    if r["notas"].startswith("Cat Island"):
        r["lat"],r["lon"]=24.3114,-75.4231; r["notas"]+="; coordenadas corregidas (original: 24°27'N 75°07'W, probable error de transcripción)"
    if r["notas"].startswith("Exuma Island"):
        r["lat"],r["lon"]=23.5230,-75.8401; r["notas"]+="; coordenadas corregidas (original: 24°15'N 76°30'W)"
for i,r in enumerate(rows,1): r["id"]=f"L{i:03d}"
cols=["fuente","id","lon","lat","tipo","anio","edad_ap","edad_min_ap","edad_max_ap","incertidumbre_km","notas"]
with open("registros_literatura.csv","w",newline="",encoding="utf-8") as f:
    w=csv.DictWriter(f,fieldnames=cols); w.writeheader(); w.writerows(rows)
from collections import Counter; print(len(rows), Counter(r["tipo"] for r in rows))

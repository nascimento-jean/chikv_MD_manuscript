#!/usr/bin/env python3
"""ERA5-Land horario -> municipios/estados -> Excel por UF (padrao: Alagoas) e ano.

VERSAO ALAGOAS (derivada de ERA5_Land_Regioes_2015_2025.py): restringe os territorios a uma ou mais UFs
(--uf, padrao 27 = AL) e inclui UMIDADE: baixa tambem a temperatura do ponto de orvalho a 2 m (d2m) e
calcula a umidade relativa horaria (formula de Magnus, a=17,625 e b=243,04 C) a partir de t2m e d2m;
a diaria e a media/minimo/maximo das 24 horas UTC. Ponto de orvalho: media das 24 horas.
Para as regioes inteiras use --regiao NE (ignora --uf).

Uso: python ERA5_Land_AL_2015_2025.py --saida "C:/.../ERA5_database/Saida_AL"
Teste menor: acrescente --inicio 2015 --fim 2015.
Credenciais: ~/.cdsapirc, configurado pelo proprio usuario. Nunca envie o token.
Aceite previamente a licenca do dataset reanalysis-era5-land no site do CDS.

Dependencias:
python -m pip install -U cdsapi numpy pandas xarray netCDF4 geopandas geobr \
    scipy exactextract pyarrow xlsxwriter

METODO:
- Dados horarios de temperatura a 2 m: min/max/media das 24 horas UTC por celula.
- Chuva ERA5-Land: acumulado de 24 h publicado as 00 UTC do DIA SEGUINTE.
  Nao soma os acumulados horarios; nao aplica essa regra a outro produto ERA5.
- Depois agrega as celulas por area de intersecao com cada poligono.
  Area de celula: aproximacao esferica. Limites municipais fixos de 2020.
- tmin/tmax municipais: medias espaciais das minimas/maximas diarias das celulas.
  Nao sao o ponto mais frio/quente de todo o municipio.
- Estados calculados diretamente dos poligonos, sem media simples de municipios.
- Dia UTC. Nao representa dias civis locais dos diversos fusos do Brasil.
- Cobertura espacial minima de 95%, criterio configuravel do script.
- Temperatura mensal exige >=80% dias validos; chuva mensal exige todos os dias.
- Celulas vazias: ausentes. Sem imputacao e sem substituicao automatica por zero.

Fontes:
https://cds.climate.copernicus.eu/datasets/reanalysis-era5-land
https://confluence.ecmwf.int/pages/viewpage.action?pageId=505384848
https://cds.climate.copernicus.eu/how-to-api
https://isciences.github.io/exactextract/operations.html

Nao houve execucao de downloads autenticados na preparacao deste arquivo.
"""
from __future__ import annotations

import argparse
import calendar
import importlib.metadata
import json
import logging
import math
import shutil
import sys
import zipfile
from contextlib import contextmanager
from pathlib import Path

import numpy as np
import pandas as pd

DATASET = "reanalysis-era5-land"
REGIOES = {"NORTE": [11, 12, 13, 14, 15, 16, 17],
           "NE": [21, 22, 23, 24, 25, 26, 27, 28, 29],
           "SE": [31, 32, 33, 35], "SUL": [41, 42, 43], "CO": [50, 51, 52, 53]}
UF = {11:"RO",12:"AC",13:"AM",14:"RR",15:"PA",16:"AP",17:"TO",
      21:"MA",22:"PI",23:"CE",24:"RN",25:"PB",26:"PE",27:"AL",28:"SE",29:"BA",
      31:"MG",32:"ES",33:"RJ",35:"SP",41:"PR",42:"SC",43:"RS",50:"MS",51:"MT",52:"GO",53:"DF"}
COLS_CLIMA = ["temp_min_c", "temp_max_c", "temp_media_c", "precipitacao_mm",
              "ur_media_pct", "ur_min_pct", "ur_max_pct", "temp_orvalho_media_c"]
MAGNUS_A, MAGNUS_B = 17.625, 243.04  # Alduchov & Eskridge (1996), valida para -40 a 50 C


def argumentos():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--saida", type=Path, default=Path.cwd()/"ERA5_Land_Brasil_2015_2025")
    p.add_argument("--inicio", type=int, default=2015)
    p.add_argument("--fim", type=int, default=2025)
    p.add_argument("--uf", nargs="+", type=int, choices=sorted(UF), default=[27],
                   help="Codigos IBGE das UFs (padrao 27 = Alagoas). Ignorado se --regiao for usado.")
    p.add_argument("--regiao", nargs="+", choices=REGIOES, default=None)
    p.add_argument("--modo-anual", action="store_true", help="poucos pedidos anuais ao CDS (mais rapido na fila)")
    p.add_argument("--cobertura", type=float, default=0.95)
    p.add_argument("--dias-temperatura", type=float, default=0.80)
    a = p.parse_args()
    if not (2015 <= a.inicio <= a.fim <= 2025): p.error("Use anos entre 2015 e 2025.")
    if not (0 < a.cobertura <= 1 and 0 < a.dias_temperatura <= 1): p.error("Fracoes devem estar em (0,1].")
    return a


def carregar_municipios(raiz):
    import geopandas as gpd
    import geobr
    f = raiz/"municipios_IBGE_2020.gpkg"
    if f.exists():
        m = gpd.read_file(f)
    else:
        m = geobr.read_municipality(year=2020, code_muni="all", simplified=False)
        if m is None or m.empty: raise RuntimeError("geobr nao retornou os municipios.")
        m = m.to_crs(4326)
        m.to_file(f, driver="GPKG")
    m = m.to_crs(4326)
    m["codigo_ibge"] = pd.to_numeric(m["code_muni"]).astype("int64").astype(str)
    m["municipio"] = m["name_muni"]
    m["codigo_uf"] = m.codigo_ibge.str[:2].astype(int)
    m["uf"] = m.codigo_uf.map(UF)
    if m.codigo_ibge.duplicated().any() or m.uf.isna().any(): raise ValueError("Codigos municipais invalidos.")
    if m.geometry.is_empty.any() or m.geometry.isna().any() or not m.geometry.is_valid.all():
        raise ValueError("Malha com geometrias invalidas. Verifique o GPKG; nao sera reparado silenciosamente.")
    if set(m.codigo_uf) != set(UF): raise ValueError("Malha nao contem as 27 UFs.")
    return m


def territorios(m, regiao, ufs):
    import geopandas as gpd
    m = m[m.codigo_uf.isin(ufs)].copy()
    if m.empty: raise ValueError("Nenhum municipio nas UFs solicitadas.")
    municipios = m[["codigo_ibge", "municipio", "uf", "geometry"]].copy()
    municipios["nivel"] = "Municipio"
    estados = m[["uf", "geometry"]].dissolve(by="uf").reset_index()
    estados["codigo_ibge"] = estados.uf.map({v:str(k) for k,v in UF.items()})
    estados["municipio"] = ""  # nome nao e inventado para o nivel estadual
    estados["nivel"] = "Estado"
    g = gpd.GeoDataFrame(pd.concat([municipios, estados[municipios.columns]], ignore_index=True), crs=4326)
    g["regiao"] = regiao
    g = g.sort_values(["nivel", "codigo_ibge"]).reset_index(drop=True)
    # Inclui ilhas representadas na malha; a mascara terrestre pode nao cobri-las.
    oeste, sul, leste, norte = g.total_bounds
    area = [math.ceil((norte+0.2)*10)/10, math.floor((oeste-0.2)*10)/10,
            math.floor((sul-0.2)*10)/10, math.ceil((leste+0.2)*10)/10]
    return g, area


@contextmanager
def abrir_campo(arquivo, variavel, esperado):
    import xarray as xr
    # Em alguns pedidos, o CDS devolve ZIP mesmo com nome .nc.
    arquivos = [arquivo]
    if zipfile.is_zipfile(arquivo):
        destino = arquivo.with_suffix(".extraido")
        destino.mkdir(exist_ok=True)
        arquivos = []
        with zipfile.ZipFile(arquivo) as z:
            if z.testzip() is not None: raise ValueError(f"ZIP corrompido: {arquivo}")
            for i, nome in enumerate(z.namelist()):
                if nome.lower().endswith(".nc"):
                    f = destino/f"parte_{i}.nc"
                    if not f.exists() or f.stat().st_mtime < arquivo.stat().st_mtime:
                        with z.open(nome) as origem, f.open("wb") as alvo: shutil.copyfileobj(origem, alvo)
                    arquivos.append(f)
        if not arquivos: raise ValueError(f"ZIP sem NetCDF: {arquivo}")
    datasets = []
    try:
        for f in arquivos:
            ds = xr.open_dataset(f)
            if "valid_time" in ds.dims: ds = ds.rename({"valid_time":"time"})
            datasets.append(ds)
        ds = datasets[0] if len(datasets)==1 else xr.combine_by_coords(datasets)
        v = ds[variavel]
        if "expver" in v.dims:
            ordem = sorted(v.expver.values.tolist(), key=lambda x: (str(x) not in ("1","0001"),str(x)))
            combinado = v.sel(expver=ordem[0], drop=True)
            for ex in ordem[1:]: combinado = combinado.combine_first(v.sel(expver=ex,drop=True))
            v = combinado  # prioriza consolidado; usa preliminar so onde falta
        for d in list(v.dims):
            if d not in ("time","latitude","longitude"):
                if v.sizes[d] != 1: raise ValueError(f"Dimensao inesperada: {d}")
                v = v.isel({d:0}, drop=True)
        v = v.assign_coords(longitude=((v.longitude+180)%360)-180).sortby("longitude").sortby("latitude",ascending=False).sortby("time")
        tempos = pd.DatetimeIndex(v.time.values)
        if not tempos.equals(pd.DatetimeIndex(esperado)):
            raise ValueError(f"Horas ausentes, repetidas ou inesperadas em {arquivo}")
        unidade = str(v.attrs.get("units", "")).lower()
        if variavel in ("t2m", "d2m") and unidade not in ("k", "kelvin"): raise ValueError(f"Unidade {variavel} inesperada: {unidade}")
        if variavel == "tp" and unidade not in ("m", "m of water equivalent"): raise ValueError(f"Unidade tp inesperada: {unidade}")
        yield v.transpose("time", "latitude", "longitude")
    finally:
        for ds in datasets: ds.close()


def baixar(client, pasta, variavel, ano, mes, area, primeiro_dia=False):
    dias = [1] if primeiro_dia else list(range(1,calendar.monthrange(ano,mes)[1]+1))
    horas = ["00:00"] if variavel=="tp" else [f"{h:02d}:00" for h in range(24)]
    nome_cds = {"t2m": "2m_temperature", "d2m": "2m_dewpoint_temperature", "tp": "total_precipitation"}[variavel]
    tempos = pd.DatetimeIndex([pd.Timestamp(ano,mes,d)+pd.Timedelta(hours=int(h[:2])) for d in dias for h in horas])
    nome = f"{variavel}_{ano}_{mes:02d}" + ("_dia01" if primeiro_dia else "")
    f = pasta/(nome+".nc")
    pedido = {"variable":[nome_cds],
              "year":[str(ano)], "month":[f"{mes:02d}"], "day":[f"{d:02d}" for d in dias],
              "time":horas, "area":area, "data_format":"netcdf", "download_format":"unarchived"}
    if f.exists():
        with abrir_campo(f,variavel,tempos): pass
        return f, tempos
    part = pasta/(nome+".part")
    logging.info("CDS %s %d-%02d%s", variavel,ano,mes," dia01" if primeiro_dia else "")
    client.retrieve(DATASET,pedido,str(part))
    with abrir_campo(part,variavel,tempos): pass
    part.replace(f)
    f.with_suffix(".request.json").write_text(json.dumps(pedido,indent=2),encoding="utf-8")
    return f,tempos


LADDER_MESES = [12, 6, 4, 3, 2, 1]   # meses por pedido, do maior ao menor (o CDS recusa pedidos "grandes demais")
_n_atual = {}


def baixar_ano(client, pasta, ano, area):
    """Modo agrupado: poucos pedidos maiores (varios meses por pedido, uma variavel por vez), depois
    fatiados nos MESMOS arquivos mensais que o modo normal produz. Pula o que ja existe. Se o CDS
    recusar o tamanho ("cost limits exceeded"), reduz o numero de meses por pedido automaticamente."""
    import requests
    anual = pasta/"anual"; anual.mkdir(exist_ok=True)
    horas24 = [f"{h:02d}:00" for h in range(24)]
    nomes = {"t2m": "2m_temperature", "d2m": "2m_dewpoint_temperature", "tp": "total_precipitation"}
    def dias_mes(m): return pd.date_range(f"{ano}-{m:02d}-01", periods=calendar.monthrange(ano, m)[1], freq="D")
    def tempos(dias, horas): return pd.DatetimeIndex([d+pd.Timedelta(hours=int(h[:2])) for d in dias for h in horas])
    def fatiar(arq, variavel, esperado, destinos):
        faltam = [(f, t) for f, t in destinos if not f.exists()]
        if not faltam: return
        with abrir_campo(arq, variavel, esperado) as v:
            for f, t in faltam:
                part = f.with_suffix(".part")
                v.sel(time=t).to_dataset(name=variavel).to_netcdf(part)
                with abrir_campo(part, variavel, t): pass
                part.replace(f)
                logging.info("Fatiado %s", f.name)
    for variavel in ("t2m", "d2m", "tp"):
        horas = ["00:00"] if variavel == "tp" else horas24
        chave = "tp" if variavel == "tp" else "hora"
        # destinos[mes] = arquivos mensais produzidos a partir dos dados daquele mes
        destinos = {}
        for m in range(1, 13):
            d = [(pasta/f"{variavel}_{ano}_{m:02d}.nc", tempos(dias_mes(m), horas))]
            if variavel == "tp": d.append((pasta/f"tp_{ano}_{m:02d}_dia01.nc", tempos([pd.Timestamp(ano, m, 1)], horas)))
            destinos[m] = d
        meses = [m for m in range(1, 13) if any(not f.exists() for f, _ in destinos[m])]
        while meses:
            n = _n_atual.get(chave, LADDER_MESES[0])
            bloco = meses[:n]
            nome = f"{variavel}_{ano}_m{bloco[0]:02d}-{bloco[-1]:02d}"
            arq = anual/(nome+".nc")
            if not arq.exists():
                pedido = {"variable": [nomes[variavel]], "year": [str(ano)], "month": [f"{m:02d}" for m in bloco],
                          "day": [f"{d:02d}" for d in range(1, 32)] if len(bloco) > 1 else [f"{d.day:02d}" for d in dias_mes(bloco[0])],
                          "time": horas, "area": area, "data_format": "netcdf", "download_format": "unarchived"}
                part = anual/(nome+".part")
                logging.info("CDS agrupado %s (%d meses por pedido)", nome, len(bloco))
                try:
                    client.retrieve(DATASET, pedido, str(part))
                except requests.HTTPError as e:
                    menores = [x for x in LADDER_MESES if x < n]
                    if "cost limits" in str(e) and menores:
                        _n_atual[chave] = menores[0]
                        logging.info("Pedido grande demais; reduzindo para %d meses por pedido", menores[0])
                        continue
                    raise
                part.replace(arq)
                arq.with_suffix(".request.json").write_text(json.dumps(pedido, indent=2), encoding="utf-8")
            esp = tempos([d for m in bloco for d in dias_mes(m)], horas)
            fatiar(arq, variavel, esp, [x for m in bloco for x in destinos[m]])
            meses = meses[len(bloco):]


def pesos_territoriais(campo, g):
    from exactextract import exact_extract
    from exactextract.raster import NumPyRasterSource
    from scipy.sparse import csr_matrix
    lat, lon = campo.latitude.values, campo.longitude.values
    dy, dx = float(abs(np.diff(lat).mean())),float(abs(np.diff(lon).mean()))
    if not np.allclose(np.diff(lat),-dy) or not np.allclose(np.diff(lon),dx): raise ValueError("Grade nao regular.")
    extent = [lon[0]-dx/2, lat[-1]-dy/2, lon[-1]+dx/2, lat[0]+dy/2]
    raster = NumPyRasterSource(np.ones((len(lat),len(lon)),dtype="float32"),*extent,srs_wkt=g.crs.to_wkt())
    inter = exact_extract(raster,g,["cell_id","coverage"],output="pandas")
    # Area esferica por linha da grade (m2); cobertura exata na grade lon/lat.
    linha_area = 6371007.18**2*np.deg2rad(dx)*(np.sin(np.deg2rad(lat+dy/2))-np.sin(np.deg2rad(lat-dy/2)))
    rr, cc, ww = [], [], []
    for i, registro in inter.iterrows():
        ids=np.asarray(registro.cell_id,dtype=int)
        w=np.asarray(registro.coverage,dtype=float)*linha_area[ids//len(lon)]
        rr.extend([i]*len(ids)); cc.extend(ids); ww.extend(w)
    mat=csr_matrix((ww,(rr,cc)),shape=(len(g),len(lat)*len(lon)))
    den=np.asarray(mat.sum(axis=1)).ravel()
    if np.any(den<=0): raise ValueError("Territorio sem intersecao com a grade solicitada.")
    return mat,den,lat.copy(),lon.copy()


def media_espacial(valores, pesos, cobertura_min):
    mat,den,_,_=pesos
    a=np.asarray(valores,dtype=float).ravel()
    ok=np.isfinite(a)
    cobertura=np.asarray(mat@ok.astype(float)).ravel()/den
    numerador=np.asarray(mat@np.where(ok,a,0.0)).ravel()
    valido=den*cobertura
    media=np.divide(numerador,valido,out=np.full(len(den),np.nan),where=valido>0)
    media[cobertura<cobertura_min]=np.nan
    return media,np.clip(cobertura,0,1)


def resumir_mensal(d, fracao_min):
    chaves=["nivel","codigo_ibge","municipio","uf","regiao"]
    res=[]
    for key,z in d.groupby(chaves,dropna=False,sort=False):
        dias=len(z)
        r=dict(zip(chaves,key)); r.update(ano=int(z.data.dt.year.iloc[0]),mes=int(z.data.dt.month.iloc[0]),dias_esperados=dias)
        for col in COLS_CLIMA:
            n=int(z[col].notna().sum()); r["dias_validos_"+col]=n
            r[col]=float(z[col].mean()) if col!="precipitacao_mm" and n/dias>=fracao_min else np.nan
            if col=="precipitacao_mm":
                r[col]=float(z[col].sum()) if n==dias else np.nan
                r["precipitacao_parcial_mm"]=float(z[col].sum(min_count=1))
        for nome,col,operacao in [("temp_min_absoluta_c","temp_min_c","min"),("temp_max_absoluta_c","temp_max_c","max")]:
            r[nome]=float(getattr(z[col],operacao)()) if z[col].notna().mean()>=fracao_min else np.nan
        r["cobertura_temperatura_media"]=float(z.cobertura_temperatura.mean())
        r["cobertura_precipitacao_media"]=float(z.cobertura_precipitacao.mean())
        res.append(r)
    return pd.DataFrame(res)


class ExcelAnual:
    def __init__(self,arquivo):
        import xlsxwriter
        self.arquivo=arquivo; self.parcial=arquivo.with_suffix(".part.xlsx")
        self.wb=xlsxwriter.Workbook(str(self.parcial),{"constant_memory":True})
        self.header=self.wb.add_format({"bold":True,"bg_color":"#24445C","font_color":"white","text_wrap":True})
        self.num=self.wb.add_format({"num_format":"0.00"})
        self.data=self.wb.add_format({"num_format":"dd/mm/yyyy"})
        self.pct=self.wb.add_format({"num_format":"0.0%"})
        self.abas={}

    def escrever(self,nome,df):
        if nome not in self.abas:
            s=self.wb.add_worksheet(nome); s.freeze_panes(1,2); s.hide_gridlines(2)
            s.set_column(0,len(df.columns)-1,21); s.set_row(0,44)
            s.write_row(0,0,list(df.columns),self.header)
            self.abas[nome]=[s,1,list(df.columns)]
        s,linha,cols=self.abas[nome]
        if cols!=list(df.columns): raise ValueError("Colunas inconsistentes ao anexar dados.")
        if linha+len(df)>1048576: raise ValueError(f"Limite de linhas do Excel excedido: {nome}")
        for row in df.itertuples(index=False,name=None):
            for j,v in enumerate(row):
                if pd.isna(v): continue
                if isinstance(v,(pd.Timestamp,)):
                    s.write_datetime(linha,j,v.to_pydatetime(),self.data)
                elif isinstance(v,(int,float,np.number)):
                    fmt=self.pct if cols[j].startswith("cobertura_") else self.num if cols[j] in COLS_CLIMA or cols[j].endswith("_c") or cols[j].endswith("_mm") else None
                    s.write_number(linha,j,float(v),fmt)
                else: s.write_string(linha,j,str(v))
            linha+=1
        self.abas[nome][1]=linha

    def fechar(self,notas):
        self.escrever("Metodologia",pd.DataFrame(notas,columns=["item","descricao"]))
        for s,linha,cols in self.abas.values(): s.autofilter(0,0,linha-1,len(cols)-1)
        self.wb.close()
        with zipfile.ZipFile(self.parcial) as z:
            if z.testzip() is not None: raise ValueError("Excel corrompido.")
        self.parcial.replace(self.arquivo)


def executar(a):
    import cdsapi
    a.saida.mkdir(parents=True,exist_ok=True)
    logging.basicConfig(level=logging.INFO,format="%(asctime)s %(message)s",
                        handlers=[logging.StreamHandler(),logging.FileHandler(a.saida/"execucao.log",encoding="utf-8")])
    m=carregar_municipios(a.saida)
    client=cdsapi.Client()  # le ~/.cdsapirc; nao registra o token em arquivo de resultados
    notas=[("Fonte","Copernicus CDS ERA5-Land horario; DOI 10.24381/cds.e2161bac"),
           ("Malha","IBGE/geobr 2020, nao simplificada e fixa para toda a serie. Registrar em Methods."),
           ("Dia","UTC; temperatura instantanea nas 24 horas 00-23; chuva acumulada do dia obtida as 00 UTC seguintes."),
           ("Temperatura diaria","Min/max/media das 24 temperaturas horarias de cada celula; depois media espacial ponderada pela area coberta."),
           ("Interpretacao espacial","tmin e tmax territoriais sao medias das minimas e maximas das celulas, nao extremos pontuais de todo o territorio."),
           ("Temperatura mensal","temp_min_c: media das minimas diarias; temp_max_c: media das maximas diarias; temp_media_c: media das medias diarias."),
           ("Extremos mensais","temp_min_absoluta_c e temp_max_absoluta_c: extremos da serie diaria territorial; nao extremos horarios pontuais da grade."),
           ("Chuva","mm/dia nas abas diarias; mm/mes nas mensais. Nao somar espacialmente municipios. Estados calculados diretamente da grade."),
           ("Cobertura",f"Minimo {a.cobertura:.0%} da area de intersecao com a grade com dados validos por variavel e dia. Celulas sem 24 temperaturas sao ausentes."),
           ("Completude mensal",f"Temperatura: >= {a.dias_temperatura:.0%} dos dias. Chuva: todos os dias validos. Soma parcial separada."),
           ("Ausencias","Celula vazia e NA, nao zero. Sem preenchimento por estacao vizinha. Ilhas e litoral podem ter cobertura insuficiente."),
           ("Limites do produto","Reanalise em grade de 0.1 grau; nao sao medidas diretas em cada municipio. Min/max horarios podem diferir dos extremos instantaneos."),
           ("Umidade relativa","Calculada hora a hora de t2m e do ponto de orvalho a 2 m (d2m) pela formula de Magnus (17,625; 243,04 C), limitada a 0-100%; ur_media_pct, ur_min_pct e ur_max_pct sao media, minimo e maximo das 24 horas UTC por celula, depois media espacial; mensal = media das diarias. temp_orvalho_media_c = media diaria do ponto de orvalho."),
           ("Codigo e pedidos","Este script, .request.json, NetCDF e metadados.json documentam a extracao. Sem casos de dengue/chikungunya nesta base.")]
    (a.saida/"metadados.json").write_text(json.dumps({"dataset":DATASET,"anos":[a.inicio,a.fim],"regioes":a.regiao,"ufs":a.uf,
         "malha":2020,"cobertura_min":a.cobertura,"dias_temp_min":a.dias_temperatura,"dia":"UTC",
         "pacotes":{p:importlib.metadata.version(p) for p in ["cdsapi","numpy","pandas","xarray","geobr","exactextract","scipy","xlsxwriter"]}},indent=2),encoding="utf-8")
    # Grupos territoriais: regioes inteiras (--regiao) ou as UFs de --uf, rotuladas pelas siglas (ex.: AL).
    grupos={r:REGIOES[r] for r in a.regiao} if a.regiao else {"_".join(UF[u] for u in sorted(a.uf)):sorted(a.uf)}
    for regiao,ufs in grupos.items():
        g,area=territorios(m,regiao,ufs)
        logging.info("Territorio %s: %d municipios; area CDS [N,W,S,E] = %s",regiao,int((g.nivel=="Municipio").sum()),area)
        cache=a.saida/"NetCDF"/regiao; cache.mkdir(parents=True,exist_ok=True)
        pesos=None
        for ano in range(a.inicio,a.fim+1):
            arquivo=a.saida/f"{regiao}_{ano}.xlsx"
            excel=ExcelAnual(arquivo)
            if a.modo_anual: baixar_ano(client,cache,ano,area)
            for mes in range(1,13):
                logging.info("Processando %s %d-%02d",regiao,ano,mes)
                ft,tt=baixar(client,cache,"t2m",ano,mes,area)
                fd,td=baixar(client,cache,"d2m",ano,mes,area)
                fp,tp=baixar(client,cache,"tp",ano,mes,area)
                proximo=pd.Timestamp(ano,mes,1)+pd.offsets.MonthBegin(1)
                fe,te=baixar(client,cache,"tp",proximo.year,proximo.month,area,primeiro_dia=True)
                with abrir_campo(ft,"t2m",tt) as t, abrir_campo(fd,"d2m",td) as d2, abrir_campo(fp,"tp",tp) as p, abrir_campo(fe,"tp",te) as extra:
                    if pesos is None: pesos=pesos_territoriais(t,g)
                    for v in (t,d2,p,extra):
                        if not np.array_equal(v.latitude.values,pesos[2]) or not np.array_equal(v.longitude.values,pesos[3]):
                            raise ValueError("Grade mudou. Nao e seguro reutilizar pesos.")
                    partes=[]
                    for dia in pd.date_range(f"{ano}-{mes:02d}-01",periods=calendar.monthrange(ano,mes)[1],freq="D"):
                        h=np.asarray(t.sel(time=slice(dia,dia+pd.Timedelta(hours=23))).values,dtype=float)-273.15
                        if h.shape[0]!=24: raise ValueError("Dia nao tem 24 horas UTC.")
                        hd=np.asarray(d2.sel(time=slice(dia,dia+pd.Timedelta(hours=23))).values,dtype=float)-273.15
                        if hd.shape!=h.shape: raise ValueError("Ponto de orvalho e temperatura com horas diferentes.")
                        completo=np.isfinite(h).sum(axis=0)==24
                        # np.min/max/mean propagam NA; nao usam medias de dias parciais.
                        campos=[np.where(completo,op(h,axis=0),np.nan) for op in (np.min,np.max,np.mean)]
                        # Umidade relativa horaria (Magnus); orvalho > temperatura (erro numerico) limitado a 100%.
                        ur=100*np.exp(MAGNUS_A*hd/(MAGNUS_B+hd))/np.exp(MAGNUS_A*h/(MAGNUS_B+h))
                        ur=np.clip(ur,0,100)
                        completo_ur=completo&(np.isfinite(hd).sum(axis=0)==24)
                        campos_ur=[np.where(completo_ur,op(ur,axis=0),np.nan) for op in (np.mean,np.min,np.max)]
                        campo_orvalho=np.where(completo_ur,np.mean(hd,axis=0),np.nan)
                        alvo=dia+pd.Timedelta(days=1)
                        chuva=np.asarray((p if alvo.month==mes else extra).sel(time=alvo).values,dtype=float)*1000
                        chuva[chuva<0]=np.nan
                        z=g.drop(columns="geometry").copy(); z["data"]=dia
                        for nome,campo in zip(COLS_CLIMA,campos+[chuva]+campos_ur+[campo_orvalho]):
                            z[nome],c=media_espacial(campo,pesos,a.cobertura)
                            if nome=="temp_media_c": z["cobertura_temperatura"]=c
                            if nome=="precipitacao_mm": z["cobertura_precipitacao"]=c
                        partes.append(z)
                    diario=pd.concat(partes,ignore_index=True)
                if diario.duplicated(["nivel","codigo_ibge","data"]).any(): raise ValueError("Duplicidade diaria.")
                mensal=resumir_mensal(diario,a.dias_temperatura)
                for nivel in ("Municipio","Estado"):
                    excel.escrever(nivel+"_Diario",diario[diario.nivel==nivel].drop(columns="nivel"))
                    excel.escrever(nivel+"_Mensal",mensal[mensal.nivel==nivel].drop(columns="nivel"))
            excel.fechar(notas)
            logging.info("Excel finalizado: %s",arquivo)
    logging.info("Concluido: %d arquivos anuais.",len(grupos)*(a.fim-a.inicio+1))


if __name__=="__main__":
    executar(argumentos())

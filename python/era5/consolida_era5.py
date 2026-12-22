import sys, json
from pathlib import Path
import numpy as np
import pandas as pd

base = Path(sys.argv[1])          # Saida_AL
destino = Path(sys.argv[2]); destino.mkdir(parents=True, exist_ok=True)
anos = range(2015, 2026)

diario, mensal, est_d, est_m = [], [], [], []
for a in anos:
    f = base/f"AL_{a}.xlsx"
    diario.append(pd.read_excel(f, sheet_name="Municipio_Diario"))
    mensal.append(pd.read_excel(f, sheet_name="Municipio_Mensal"))
    est_d.append(pd.read_excel(f, sheet_name="Estado_Diario"))
    est_m.append(pd.read_excel(f, sheet_name="Estado_Mensal"))
    meto = pd.read_excel(f, sheet_name="Metodologia") if a == 2025 else None
    if a == 2025: meto25 = meto
D = pd.concat(diario, ignore_index=True); M = pd.concat(mensal, ignore_index=True)
ED = pd.concat(est_d, ignore_index=True); EM = pd.concat(est_m, ignore_index=True)
for df in (ED, EM):
    df["municipio"] = "Alagoas (estado)"
D["data"] = pd.to_datetime(D["data"]); ED["data"] = pd.to_datetime(ED["data"])

# Semana epidemiologica (SINAN/MS): domingo-sabado; SE 1 = semana com >= 4 dias no ano novo
# (equivale a: o ano epidemiologico e o ano da quarta-feira da semana; SE = (dia do ano da quarta - 1)//7 + 1).
def epi(d):
    domingo = d - pd.to_timedelta((d.dt.weekday + 1) % 7, unit="D")
    quarta = domingo + pd.Timedelta(days=3)
    return pd.DataFrame({"ano_epi": quarta.dt.year.values, "semana_epi": ((quarta.dt.dayofyear - 1)//7 + 1).values,
                         "semana_inicio_domingo": domingo.values, "semana_fim_sabado": (domingo + pd.Timedelta(days=6)).values}, index=d.index)
def add_epi(df):
    e = epi(df["data"])
    df["ano_epi"], df["semana_epi"] = e["ano_epi"], e["semana_epi"]
    df["ano_semana_epi"] = e["ano_epi"]*100 + e["semana_epi"]
    df["semana_inicio_domingo"], df["semana_fim_sabado"] = e["semana_inicio_domingo"], e["semana_fim_sabado"]
    return df
D = add_epi(D); ED = add_epi(ED)

# ---------- verificacoes ----------
n_mun = D["codigo_ibge"].nunique()
dias = pd.date_range("2015-01-01", "2025-12-31", freq="D")
assert n_mun == 102, n_mun
assert len(D) == 102*len(dias), (len(D), 102*len(dias))
assert D.duplicated(["codigo_ibge", "data"]).sum() == 0
assert (D.groupby("codigo_ibge")["data"].nunique() == len(dias)).all()
assert len(ED) == len(dias) and ED["data"].is_unique
assert len(M) == 102*132 and len(EM) == 132
print("verificacoes de linhas/datas OK:", len(D), len(ED), len(M), len(EM))

# ---------- semanal ----------
def semanal(df, chaves):
    g = df.groupby(chaves + ["ano_epi", "semana_epi", "semana_inicio_domingo", "semana_fim_sabado"], sort=True)
    s = g.agg(n_dias=("data", "count"),
              temp_min_c=("temp_min_c", "mean"), temp_max_c=("temp_max_c", "mean"), temp_media_c=("temp_media_c", "mean"),
              temp_min_absoluta_c=("temp_min_c", "min"), temp_max_absoluta_c=("temp_max_c", "max"),
              precipitacao_mm=("precipitacao_mm", "sum"),
              ur_media_pct=("ur_media_pct", "mean"), ur_min_pct=("ur_min_pct", "mean"), ur_max_pct=("ur_max_pct", "mean"),
              temp_orvalho_media_c=("temp_orvalho_media_c", "mean")).reset_index()
    s["semana_completa"] = np.where(s["n_dias"] == 7, "sim", "nao")
    s.insert(len(chaves), "ano_semana_epi", s["ano_epi"]*100 + s["semana_epi"])
    return s
ident = ["codigo_ibge", "municipio", "uf", "regiao"]
S = semanal(D, ident); ES = semanal(ED, ident)
print("semanas por municipio:", S.groupby("codigo_ibge").size().unique(), "| incompletas por municipio:", int((S[S.codigo_ibge == S.codigo_ibge.iloc[0]]["n_dias"] < 7).sum()))

# ---------- metodologia ----------
extra = pd.DataFrame([
    ("Consolidacao", "Arquivos AL_2015.xlsx ... AL_2025.xlsx concatenados sem alterar valores. No estado, o campo municipio foi rotulado 'Alagoas (estado)'."),
    ("Semana epidemiologica", "Padrao SINAN/Ministerio da Saude: semana de domingo a sabado; SE 1 e a semana com pelo menos 4 dias no ano novo (contem a primeira quarta-feira do ano). ano_epi pode diferir do ano civil nos extremos: 01-03/01/2015 pertencem a 2014-SE53 (a SE 1 de 2015 comeca em 04/01/2015); 2025-SE01 comeca em 29/12/2024; 28-31/12/2025 pertencem a 2025-SE53 (termina em 03/01/2026)."),
    ("Semanas nas bordas", "Serie diaria: 01/01/2015 a 31/12/2025. A primeira (2014-SE53, 3 dias) e a ultima (2025-SE53, 4 dias) semanas estao incompletas; ver n_dias e semana_completa no arquivo semanal. Excluir semana_completa = nao em modelos semanais, ou usar com cautela."),
    ("Resumo semanal", "temp_*: media dos valores diarios (temp_min_absoluta_c/temp_max_absoluta_c: menor minima e maior maxima diarias da semana); precipitacao_mm: soma dos dias; ur_*: media dos valores diarios (ur_min_pct e ur_max_pct = media das minimas e das maximas diarias)."),
    ("Cobertura costeira", "Pela mascara terra-mar do ERA5-Land, municipios costeiros/lagunares tem 62-92% da area com celulas validas (Marechal Deodoro ~83%). Usado limite minimo de cobertura de 50%; o valor representa a media das celulas de terra. Colunas cobertura_* trazem a fracao por linha."),
    ("Citacao", "Munoz-Sabater J. et al. (2021) ERA5-Land: a state-of-the-art global reanalysis dataset for land applications. Earth Syst. Sci. Data 13, 4349-4383. DOI 10.5194/essd-13-4349-2021. Dataset: doi:10.24381/cds.e2161bac. Contains modified Copernicus Climate Change Service information (CC-BY)."),
], columns=["item", "descricao"])
META = pd.concat([meto25, extra], ignore_index=True)

def escrever(arq, folhas):
    with pd.ExcelWriter(arq, engine="xlsxwriter", datetime_format="yyyy-mm-dd", date_format="yyyy-mm-dd") as w:
        for nome, df in folhas:
            df.to_excel(w, sheet_name=nome, index=False)
            ws = w.sheets[nome]; ws.freeze_panes(1, 0)
            if nome == "Metodologia": ws.set_column(0, 0, 24); ws.set_column(1, 1, 140)
            else: ws.set_column(0, len(df.columns)-1, 16)
    print("escrito", arq)

colunas_d = ident + ["data", "ano_epi", "semana_epi", "ano_semana_epi", "semana_inicio_domingo", "semana_fim_sabado"] + \
            [c for c in D.columns if c not in ident + ["data", "ano_epi", "semana_epi", "ano_semana_epi", "semana_inicio_domingo", "semana_fim_sabado"]]
escrever(destino/"AL_mensal_2015_2025.xlsx", [("Municipio_Mensal", M), ("Estado_Mensal", EM), ("Metodologia", META)])
escrever(destino/"AL_semanal_2015_2025.xlsx", [("Municipio_Semanal", S), ("Estado_Semanal", ES), ("Metodologia", META)])
escrever(destino/"AL_diario_2015_2025.xlsx", [("Municipio_Diario", D[colunas_d]), ("Estado_Diario", ED[colunas_d]), ("Metodologia", META)])

# 02 - Preparacao das bases analiticas (sem identificadores nominais nas saidas)
# Saidas em Manuscrito/Resultados: casos_semanais_AL.rds, casos_MD_individual.rds (sem nome),
# gal_MD.rds, clima_semanal_AL.rds, liraa_long.rds, calendario_se.rds
setwd(Sys.getenv("CHIKV_ROOT", getwd()))  # project root (see README)
suppressMessages({library(dplyr); library(tidyr); library(readxl); library(lubridate)})
out <- "Manuscrito/Resultados/"
MD6 <- "270470"; MD7 <- "2704708"

# ---------- semana epidemiologica (domingo a sabado; ano = ano da quarta-feira da semana)
se_info <- function(d) {
  d <- as.Date(d); ini <- d - (wday(d) - 1); qua <- ini + 3
  data.frame(se_ini = ini, ano_epi = year(qua), se = (yday(qua) - 1) %/% 7 + 1)
}
cal <- data.frame(se_ini = seq(as.Date("2015-01-04"), as.Date("2025-12-28"), by = "week"))
cal <- cbind(cal["se_ini"], se_info(cal$se_ini)[, c("ano_epi", "se")])
cal <- cal %>% filter(ano_epi %in% 2015:2025) %>% mutate(t = row_number())
cat("Semanas no calendario:", nrow(cal), "| SE por ano:\n"); print(table(cal$ano_epi))
saveRDS(cal, paste0(out, "calendario_se.rds"))

# ---------- populacao
pop <- read.csv(paste0(out, "populacao_AL_2015_2025.csv"), colClasses = c(cod7 = "character", cod6 = "character"))

# ---------- SINAN/DATASUS chikungunya, Alagoas, 2015-2025
vars <- c("DT_NOTIFIC","DT_SIN_PRI","ID_MN_RESI","ID_MUNICIP","NU_IDADE_N","CS_SEXO","CS_GESTANT","CS_RACA","CLASSI_FIN","CRITERIO",
          "FEBRE","MIALGIA","CEFALEIA","EXANTEMA","VOMITO","NAUSEA","DOR_COSTAS","CONJUNTVIT","ARTRITE","ARTRALGIA","PETEQUIA_N",
          "LEUCOPENIA","DOR_RETRO","DIABETES","HEMATOLOG","HEPATOPAT","RENAL","HIPERTENSA","ACIDO_PEPT","AUTO_IMUNE",
          "HOSPITALIZ","EVOLUCAO","CLINC_CHIK","RES_CHIKS1","RES_CHIKS2","RESUL_PRNT","RESUL_PCR_","TPAUTOCTO")
sin <- bind_rows(lapply(2015:2025, function(y) {
  d <- readRDS(sprintf("Dados_externos/SINAN_DATASUS/chik_AL_%d.rds", y))
  d <- d[, intersect(vars, names(d))]
  d[] <- lapply(d, function(v) if (inherits(v, "Date")) v else iconv(as.character(v), "latin1", "UTF-8", sub = ""))
  d$arquivo <- y; d }))
sin <- sin %>% mutate(DT_SIN_PRI = as.Date(DT_SIN_PRI), mun6 = substr(ID_MN_RESI, 1, 6))
cat("\nRegistros SINAN AL (todos os arquivos):", nrow(sin), "\n")
cat("Duplicatas exatas:", sum(duplicated(sin[, vars[vars %in% names(sin)]])), "\n")
sin <- sin[!duplicated(sin[, vars[vars %in% names(sin)]]), ]
sin <- cbind(sin, se_info(sin$DT_SIN_PRI)) %>% filter(ano_epi %in% 2015:2025)
cat("MD: codigos CLASSI_FIN por ano epi\n"); print(with(filter(sin, mun6 == MD6), table(ano_epi, CLASSI_FIN, useNA = "a")))
cat("MD: CRITERIO entre confirmados\n"); print(with(filter(sin, mun6 == MD6, CLASSI_FIN == "13"), table(ano_epi, CRITERIO, useNA = "a")))
# idade em anos (NU_IDADE_N: 4xxx = anos; 3xxx meses; 2xxx dias; 1xxx horas)
sin <- sin %>% mutate(idade_cod = suppressWarnings(as.numeric(NU_IDADE_N)),
                      idade = case_when(idade_cod >= 4000 ~ idade_cod - 4000, idade_cod >= 1000 ~ 0, TRUE ~ NA_real_),
                      confirmado = CLASSI_FIN %in% "13")
# casos semanais confirmados por municipio de residencia
cs <- sin %>% filter(confirmado, mun6 %in% pop$cod6) %>% count(mun6, se_ini, name = "casos")
grade <- expand.grid(mun6 = unique(pop$cod6), se_ini = cal$se_ini, stringsAsFactors = FALSE) %>% left_join(cal, by = "se_ini")
cs <- grade %>% left_join(cs, by = c("mun6", "se_ini")) %>% mutate(casos = coalesce(casos, 0L)) %>%
  left_join(pop %>% select(mun6 = cod6, ano_epi = ano, pop), by = c("mun6", "ano_epi"))
notif <- sin %>% filter(mun6 %in% pop$cod6) %>% count(mun6, se_ini, name = "notificados")
cs <- cs %>% left_join(notif, by = c("mun6", "se_ini")) %>% mutate(notificados = coalesce(notificados, 0L))
saveRDS(cs, paste0(out, "casos_semanais_AL.rds"))
cat("\nConfirmados AL por ano epi:\n"); print(cs %>% group_by(ano_epi) %>% summarise(casos = sum(casos), notif = sum(notificados)))
md_ind <- sin %>% filter(mun6 == MD6) %>% select(-ID_MN_RESI, -ID_MUNICIP, -idade_cod, -NU_IDADE_N)
saveRDS(md_ind, paste0(out, "casos_MD_individual.rds"))
cat("MD notificacoes por ano:\n"); print(table(md_ind$ano_epi, md_ind$confirmado))

# ---------- recorte local do SINAN (notificacoes feitas em MD, 2020-2025): conferencia com DATASUS
loc <- read_excel("dados_marechal_SINAN_2020-2025.xlsx") %>% mutate(DT_SIN_PRI = as.Date(DT_SIN_PRI))
loc <- cbind(loc, se_info(loc$DT_SIN_PRI))
conf_loc <- loc %>% filter(ID_MN_RESI_chr == MD6) %>% group_by(ano_epi) %>%
  summarise(notif_local = n(), conf_local = sum(CLASSI_FIN == "Chikungunya", na.rm = TRUE), lab_local = sum(CLASSI_FIN == "Chikungunya" & CRITERIO == "Laboratório", na.rm = TRUE))
saveRDS(conf_loc, paste0(out, "sinan_local_resumo.rds")); print(conf_loc)

# ---------- GAL/LACEN-AL: RT-qPCR para CHIKV
g1 <- bind_rows(readRDS("Dados_externos/GAL_2020_2024/gal_2020_2024_harmonizado.rds"),
                readRDS("Dados_externos/GAL_2020_2024/gal_2022_JulSet_harmonizado.rds"))  # jul-set 2022, gerado por 02b
g2 <- read_excel("dados_CHIKV_GAL_2025_AL_completo.xlsx")  # banco unico 2025 (D e ND), gerado por 02a
pad <- function(d) d %>% transmute(req = as.character(Requisição), mun6 = substr(as.character(`IBGE Município de Residência`), 1, 6), uf = `Estado de Residência`,
                                    dt_sint = as.Date(`Data do 1º Sintomas`), dt_col = as.Date(`Data da Coleta`),
                                    idade = as.numeric(Idade), tipo_idade = `Tipo Idade`, sexo = Sexo, resultado = Chikungunya,
                                    ct = suppressWarnings(as.numeric(gsub(",", ".", as.character(`Valor CT`)))))
gal <- bind_rows(pad(g1) %>% mutate(extrato = "2020-2024"), pad(g2) %>% mutate(extrato = "2025",
            agravo = g2$`Agravo da Requisição`)) %>%
  distinct(req, dt_col, resultado, ct, .keep_all = TRUE) %>%   # remove duplicatas exatas e sobreposicao entre extratos
  mutate(ct = ifelse(!is.na(ct) & ct == 2124, 21.24, ct)) %>%   # erro de digitacao confirmado pelo autor em 22/12/2026 (2124 = 21,24)
  mutate(ano_col = year(dt_col), idade = ifelse(tipo_idade == "Ano(s)", idade, 0),
         dias_col = as.numeric(dt_col - dt_sint), dias_col = ifelse(dias_col < 0 | dias_col > 60, NA, dias_col),
         ct_valido = !is.na(ct) & ct >= 10 & ct <= 45)
cat("\nGAL: Ct fora de 10-45 entre detectaveis:", sum(gal$resultado == "Detectável" & !is.na(gal$ct) & !gal$ct_valido), "\n")
gal <- cbind(gal, se_info(gal$dt_col) %>% rename(se_col_ini = se_ini, ano_epi_col = ano_epi, se_col = se))
gal <- gal %>% mutate(se_sint_ini = dt_sint - (wday(dt_sint) - 1))
gal <- gal %>% filter(uf == "AL", ano_col %in% 2020:2025)
saveRDS(gal %>% select(-tipo_idade), paste0(out, "gal_AL.rds"))
cat("GAL AL por ano x resultado:\n"); print(table(gal$ano_col, gal$resultado))
cat("GAL MD por ano x resultado:\n"); print(with(filter(gal, mun6 == MD6), table(ano_col, resultado)))

# ---------- clima ERA5-Land semanal
cl <- read_excel("Dados_externos/ERA5_Land_AL/AL_semanal_2015_2025.xlsx", sheet = "Municipio_Semanal") %>%
  transmute(cod7 = as.character(codigo_ibge), mun6 = substr(cod7, 1, 6), ano_epi_era = ano_epi, se_era = semana_epi,
            se_ini = as.Date(semana_inicio_domingo), n_dias, tmed = temp_media_c, tmin = temp_min_c, tmax = temp_max_c,
            chuva = precipitacao_mm, ur = ur_media_pct)
chk <- cl %>% filter(mun6 == MD6) %>% inner_join(cal, by = "se_ini")
cat("\nERA5 x calendario: SE discordantes:", sum(chk$se != chk$se_era | chk$ano_epi != chk$ano_epi_era), "de", nrow(chk), "\n")
cat("Unidade da chuva semanal (MD, media e max):", mean(chk$chuva), max(chk$chuva), "\n")
saveRDS(cl, paste0(out, "clima_semanal_AL.rds"))

# ---------- LIRAa/LIA
l <- read_excel("dados LIRAa-LIA AL 2020-2026.xlsx", col_names = FALSE, .name_repair = "minimal")
anos_col <- rep(2020:2026, each = 4); ciclo_col <- rep(1:4, 7)
periodo <- as.character(unlist(l[6, 3:30]))
li <- l[8:nrow(l), ]; names(li) <- c("rs", "municipio", paste0("c", 3:30))
li <- li %>% pivot_longer(starts_with("c"), names_to = "col", values_to = "iip_txt") %>%
  mutate(k = as.integer(sub("c", "", col)) - 2, ano = anos_col[k], ciclo = ciclo_col[k], periodo = trimws(periodo[k]),
         iip = suppressWarnings(as.numeric(iip_txt)), ovt = iip_txt %in% "OVT")
parse_per <- function(p, ano) {
  if (is.na(p)) return(c(NA, NA)); p <- toupper(trimws(gsub("[\\s\u00a0]+", " ", p, perl = TRUE)))
  if (grepl("^ATÉ", p)) { f <- dmy(sub("ATÉ ", "", p)); return(c(NA, as.numeric(f))) }
  pr <- strsplit(p, " A ")[[1]]; f <- dmy(pr[2]); i <- pr[1]
  i <- if (grepl("^\\d{1,2}/\\d{1,2}$", i)) dmy(paste0(i, "/", year(f))) else dmy(i)
  c(as.numeric(i), as.numeric(f)) }
pp <- t(mapply(parse_per, li$periodo, li$ano))
li$ini <- as.Date(pp[, 1], origin = "1970-01-01"); li$fim <- as.Date(pp[, 2], origin = "1970-01-01")
norm <- function(x) toupper(iconv(trimws(x), "UTF-8", "ASCII//TRANSLIT"))
mal <- readRDS("Dados_externos/Malha_AL/municipios_AL.rds"); mal <- data.frame(cod6 = as.character(mal$cod6), nome = mal$nome)
li <- li %>% mutate(chave = norm(municipio)) %>% left_join(mal %>% mutate(chave = norm(nome)) %>% select(chave, mun6 = cod6), by = "chave")
cat("\nLIRAa: municipios sem codigo:", unique(li$municipio[is.na(li$mun6)]), "\n")
cat("LIRAa: periodos por ano/ciclo\n"); print(distinct(li, ano, ciclo, periodo, ini, fim))
cat("LIRAa MD:\n"); print(li %>% filter(mun6 == MD6) %>% select(ano, ciclo, ini, fim, iip, ovt) %>% as.data.frame())
cat("OVT:", sum(li$ovt), "| IIP validos:", sum(!is.na(li$iip)), "\n")
saveRDS(li %>% select(rs, municipio, mun6, ano, ciclo, ini, fim, iip, ovt), paste0(out, "liraa_long.rds"))

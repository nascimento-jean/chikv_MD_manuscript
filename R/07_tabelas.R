# 07 - Tabelas do manuscrito (em ingles): CSV, XLSX e DOCX (uma tabela por pagina); material suplementar ESM_1.xlsx
setwd(Sys.getenv("CHIKV_ROOT", getwd()))  # project root (see README)
suppressMessages({library(dplyr); library(tidyr); library(flextable); library(officer); library(writexl)})
out <- "Manuscrito/Resultados/"; tb <- "Manuscrito/Tables/"
S <- readRDS(paste0(out, "resultados_surtos_lab.rds")); C <- readRDS(paste0(out, "resultados_clima.rds")); Li <- readRDS(paste0(out, "resultados_liraa.rds"))
f0 <- function(x) formatC(x, format = "f", digits = 0, big.mark = ","); f1 <- function(x) formatC(x, format = "f", digits = 1, big.mark = ",")
f2 <- function(x) formatC(x, format = "f", digits = 2); pv <- function(p) ifelse(is.na(p), "-", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
ci <- function(e, l, h, d = 2) paste0(formatC(e, format = "f", digits = d), " (", formatC(l, format = "f", digits = d), "-", formatC(h, format = "f", digits = d), ")")
T <- list(); notas <- list(); tit <- list()

# ---------- Table 1
a <- S$anual
T$Table1 <- a %>% transmute(Year = ano_epi, `Population` = f0(pop_MD), `Notified` = notif_MD, `Confirmed` = casos_MD,
  `Laboratory criterion` = lab_MD, `Clinical-epidemiological criterion` = clin_MD, `Incidence (per 100,000)` = f1(inc_MD),
  `Rank among 102 municipalities` = ifelse(casos_MD > 0, as.character(rank_MD), "-"), `Alagoas: confirmed` = f0(casos_AL), `Alagoas: incidence (per 100,000)` = f1(inc_AL))
tot <- data.frame(Year = "2015-2025", Population = "-", Notified = sum(a$notif_MD), Confirmed = sum(a$casos_MD), `Laboratory criterion` = sum(a$lab_MD),
  `Clinical-epidemiological criterion` = sum(a$clin_MD), `Incidence (per 100,000)` = "-", `Rank among 102 municipalities` = "-",
  `Alagoas: confirmed` = f0(sum(a$casos_AL)), `Alagoas: incidence (per 100,000)` = "-", check.names = FALSE)
T$Table1 <- bind_rows(T$Table1 %>% mutate(Year = as.character(Year)), tot)
tit$Table1 <- "Table 1 Notified and confirmed chikungunya cases among residents of Marechal Deodoro and in Alagoas, by epidemiological year of symptom onset, 2015-2025"
notas$Table1 <- "Source: SINAN/DATASUS (residents; confirmed = final classification chikungunya). Population: IBGE estimates and 2022 Census; 2023 interpolated. Rank: position of Marechal Deodoro by annual incidence among the 102 municipalities of Alagoas (1 = highest)."

# ---------- Table 2
e <- S$episodios; lab <- S$perfil %>% filter(var == "lab")
T$Table2 <- e %>% transmute(Outbreak = ano_ini, `Epidemiological weeks` = paste0(se_ini_n, "-", se_fim_n), `Duration (weeks)` = semanas,
  `Cases in outbreak period` = casos, `Attack rate (per 100,000)` = f1(ataque), `Peak week` = pico_se, `Cases at peak week` = pico_casos,
  `Peak incidence (per 100,000)` = f1(pico_inc), `Weeks from onset to peak` = n_sem - 1,
  `Growth rate r per week (95% CI)` = ci(r, r_lo, r_hi), `Doubling time, days (95% CI)` = ci(dup_dias, dup_lo, dup_hi, 1))
tit$Table2 <- "Table 2 Characteristics of the chikungunya outbreaks identified in Marechal Deodoro, 2015-2025"
notas$Table2 <- paste0("Outbreak: at least three weeks with weekly incidence above the epidemic threshold (mean + 2 SD of non-epidemic weeks, iteratively estimated: ",
  f2(S$limiares["lim2"]), " cases per 100,000 per week); the same periods were obtained with mean + 3 SD (", f2(S$limiares["lim3"]),
  "). Growth rate r: quasi-Poisson regression of weekly cases from the first outbreak week to the peak week; doubling time = 7 ln 2 / r.")

# ---------- Table 3
P <- S$perfil; anos <- sort(unique(as.character(S$episodios$ano_ini))); P <- P %>% filter(as.character(ano) %in% anos)
lab3 <- c(sexo_f = "Female sex", lab = "Laboratory criterion", FEBRE = "Fever", ARTRALGIA = "Arthralgia", ARTRITE = "Arthritis", MIALGIA = "Myalgia",
          CEFALEIA = "Headache", EXANTEMA = "Rash", DOR_COSTAS = "Back pain", NAUSEA = "Nausea", VOMITO = "Vomiting", CONJUNTVIT = "Conjunctivitis",
          DOR_RETRO = "Retro-orbital pain", HIPERTENSA = "Hypertension", DIABETES = "Diabetes", hosp = "Hospitalization", obito = "Death due to chikungunya")
linha <- function(v) { x <- P %>% filter(var == v); r <- setNames(sprintf("%d/%d (%.1f)", x$k, x$n, 100 * x$k / x$n), as.character(x$ano))
  data.frame(Characteristic = lab3[[v]], t(r), p = pv(x$p[1]), check.names = FALSE) }
id <- S$idade %>% filter(as.character(ano) %in% anos)
fx <- S$faixa %>% filter(as.character(ano) %in% anos, !is.na(faixa))
fxl <- fx %>% mutate(txt = sprintf("%d (%.1f)", n, pct)) %>% select(ano, faixa, txt) %>% pivot_wider(names_from = ano, values_from = txt) %>%
  mutate(Characteristic = paste("  Age", faixa, "years"), p = "") %>% select(Characteristic, all_of(anos), p)
T$Table3 <- bind_rows(
  data.frame(Characteristic = "Confirmed cases, n", t(setNames(as.character(id$n), as.character(id$ano))), p = "", check.names = FALSE),
  linha("sexo_f"),
  data.frame(Characteristic = "Age, years, median (IQR)", t(setNames(sprintf("%.0f (%.0f-%.0f)", id$med, id$q1, id$q3), as.character(id$ano))), p = pv(S$p_idade), check.names = FALSE),
  data.frame(Characteristic = "Age group, n (%)", t(setNames(rep("", length(anos)), anos)), p = pv(S$p_faixa), check.names = FALSE), fxl,
  bind_rows(lapply(c("lab", "FEBRE", "ARTRALGIA", "ARTRITE", "MIALGIA", "CEFALEIA", "EXANTEMA", "DOR_COSTAS", "NAUSEA", "VOMITO", "CONJUNTVIT", "DOR_RETRO",
                     "HIPERTENSA", "DIABETES", "hosp", "obito"), linha)))
tit$Table3 <- "Table 3 Demographic and clinical characteristics of confirmed chikungunya cases among residents of Marechal Deodoro in the three outbreak years"
notas$Table3 <- "Values are n/N (%) unless stated otherwise; N excludes records with the field blank or ignored. All confirmed cases with symptom onset in the outbreak year were included. p values: chi-squared test (Fisher's exact test with Monte Carlo simulation when expected counts < 5) for proportions; Kruskal-Wallis test for age. IQR, interquartile range."

# ---------- Table 4
g <- S$gal_ano %>% arrange(ano_col, md)
T$Table4 <- g %>% transmute(Year = ano_col, Residence = ifelse(md, "Marechal Deodoro", "Other municipalities of Alagoas"), `Tests` = f0(exames),
  `Valid results` = f0(validos), `Detectable` = f0(detect), `Positivity, % (95% CI)` = sprintf("%.1f (%.1f-%.1f)", pos, pmax(pos_lo, 0), pos_hi),
  `Days onset to collection, median` = ifelse(is.na(dias_med), "-", f0(dias_med)))
tit$Table4 <- "Table 4 Chikungunya virus RT-qPCR results at the Central Public Health Laboratory of Alagoas (LACEN-AL), by year of sample collection and municipality of residence, 2020-2025"
notas$Table4 <- paste0("Source: Laboratory Environment Manager (GAL), RT-qPCR for chikungunya virus (multiplex Zika, dengue and chikungunya assay). Valid results: detectable or not detectable; tests recorded as inconclusive or not tested were excluded from the denominator. ",
  "Records duplicated within or across extracts were counted once. In July-September 2022 the test was recorded as a CHIKV-specific RT-qPCR (same kit). Marechal Deodoro had no tests in 2020 and 2023. ",
  "Positivity: detectable/valid results, with Wilson 95% confidence interval.")

# ---------- Table 5
md <- C$md_dlnm %>% mutate(Setting = "Marechal Deodoro, time series (n = 574 weeks)", Model = recode(esp, I = "I: seasonality", II = "II: seasonality + year", III = "III: II + cases in previous week"))
pa <- C$painel %>% mutate(Setting = "Alagoas, panel of 102 municipalities", Model = recode(esp, A = "A: municipality + year + week of year", B = "B: municipality x year + week of year", C = "C: A + cases in previous week"))
T$Table5 <- bind_rows(md, pa) %>% mutate(Exposure = recode(var, tmed = "Mean temperature", ur = "Relative humidity", chuva = "Precipitation")) %>%
  transmute(Setting, Model, Exposure, `Cumulative RR, lag 0-12 weeks (95% CI)` = ci(rr, lo, hi)) %>%
  pivot_wider(names_from = Exposure, values_from = `Cumulative RR, lag 0-12 weeks (95% CI)`)
sdm <- C$sds; sdp <- C$painel_sd
tit$Table5 <- "Table 5 Cumulative association between weekly climate variables (lag 0-12 weeks) and confirmed chikungunya cases, expressed as rate ratio per 1 SD increase"
notas$Table5 <- paste0("RR, rate ratio; CI, confidence interval. Distributed lag models with linear exposure and natural spline (3 df) for the lag. Marechal Deodoro: negative binomial generalized additive models with cyclic spline of week of year and population offset. Panel: Poisson models with high-dimensional fixed effects and population offset; standard errors clustered by municipality. ",
  "1 SD in Marechal Deodoro: temperature ", f2(sdm["tmed"]), " degrees C, humidity ", f2(sdm["ur"]), "%, precipitation ", f1(sdm["chuva"]), " mm/week; in the panel: ",
  f2(sdp["tmed"]), " degrees C, ", f2(sdp["ur"]), "% and ", f1(sdp["chuva"]), " mm/week. Leave-one-year-out cross-validation (model with seasonality only as reference): the predictive log-likelihood was lower with each climate variable in every year (sum of differences: temperature ",
  f1(sum(C$md_cv$dll[C$md_cv$var == "tmed"])), ", humidity ", f1(sum(C$md_cv$dll[C$md_cv$var == "ur"])), ", precipitation ", f1(sum(C$md_cv$dll[C$md_cv$var == "chuva"])), ").")

# ---------- Table 6
pi <- Li$painel_iip %>% filter(termo %in% c("iip", "classeAlerta", "classeRisco"))
rot <- c(A = "A: unadjusted", B = "B: adjusted for cases in the 4 weeks before the survey", C = "C: as B, IIP category (reference < 1%)",
         D = "D: as B, including 2021 (approximate start dates)", E1 = "E1: as B, outcome in weeks 1-4 after the survey", E2 = "E2: as B, outcome in weeks 5-8 after the survey")
T$Table6 <- pi %>% transmute(Model = rot[mod], Term = recode(termo, iip = "IIP, per 1 percentage point", classeAlerta = "IIP 1.0-3.9% (alert)", classeRisco = "IIP >= 4.0% (risk)"),
  `Observations` = n, `RR (95% CI)` = ci(rr, lo, hi), p = pv(p))
sp <- Li$md_spear %>% filter(periodo == "2022-2025")
tit$Table6 <- "Table 6 Association between the building infestation index (IIP) of each LIRAa/LIA survey and confirmed chikungunya cases in the following 8 weeks, Alagoas, 2022-2025"
notas$Table6 <- paste0("Poisson models with municipality and survey (year x cycle) fixed effects and offset for population-time; standard errors clustered by municipality. Observations: municipality-survey pairs with complete data (municipalities without any case are dropped by the fixed effects). ",
  "In Marechal Deodoro alone, the Spearman correlation between the IIP and cases in weeks 1-4 after the survey was rho = ", f2(sp$rho[sp$y == "pos1_4"]), " (p = ", pv(sp$p[sp$y == "pos1_4"]), "; ", sp$n[sp$y == "pos1_4"], " surveys) and in weeks 5-8, rho = ",
  f2(sp$rho[sp$y == "pos5_8"]), " (p = ", pv(sp$p[sp$y == "pos5_8"]), "). LIRAa, Rapid Survey of Aedes aegypti Indices; LIA, Sample Index Survey.")

# ---------- saida: CSV, XLSX, DOCX
for (n in names(T)) write.csv(T[[n]], paste0(tb, n, ".csv"), row.names = FALSE, fileEncoding = "UTF-8")
write_xlsx(T, paste0(tb, "Tables_manuscript.xlsx"))
doc <- read_docx()
for (n in names(T)) {
  ft <- flextable(T[[n]]) %>% font(fontname = "Times New Roman", part = "all") %>% fontsize(size = 8, part = "all") %>% bold(part = "header") %>%
    theme_booktabs() %>% align(j = -1, align = "center", part = "all") %>% autofit() %>% set_table_properties(layout = "autofit", width = 1)
  doc <- doc %>% body_add_par(tit[[n]], style = "Normal") %>% body_add_flextable(ft) %>% body_add_par(notas[[n]], style = "Normal")
  if (n != tail(names(T), 1)) doc <- doc %>% body_add_break() }
doc <- doc %>% body_end_section_landscape()
print(doc, target = paste0(tb, "Tables_manuscript.docx"))
saveRDS(list(T = T, tit = tit, notas = notas), paste0(out, "tabelas_finais.rds"))

# ---------- material suplementar (Online Resource 1)
esm <- list(
  `S1 Weekly series MD` = S$md %>% transmute(week_start = se_ini, epi_year = ano_epi, epi_week = se, confirmed = casos, notified = notificados, population = pop, incidence = inc, outbreak = ep2),
  `S2 Outbreaks sensitivity` = S$episodios_sens %>% transmute(criterion = criterio, start = inicio, end = fim, weeks = semanas, cases = casos, peak_week = pico_se),
  `S3 Climate anomalies` = C$anomalias %>% transmute(outbreak = ano, reference = recode(referencia, inicio = "onset", pico = "peak"), window_weeks = janela,
                                                      z_temperature = tmed, z_humidity = ur, z_precipitation = chuva, temperature_C = tmed_abs, humidity_pct = ur_abs, precipitation_mm_window = chuva_abs),
  `S4 Lag-response MD` = C$md_lag, `S5 Lag-response panel` = C$painel_lag,
  `S6 Cross-validation MD` = C$md_cv %>% rename(exposure = var, year_left_out = ano, loglik_climate = ll1, loglik_seasonal = ll0, observed = obs, predicted_climate = prev1, predicted_seasonal = prev0, difference = dll),
  `S7 LIRAa MD cycles` = Li$md_ciclos %>% transmute(year = ano, cycle = ciclo, start = ini, end = fim, start_approximated = ini_aprox, IIP = iip, class = classe,
                                                    cases_4wk_before = pre4, cases_wk1_4_after = pos1_4, cases_wk5_8_after = pos5_8, humidity_4wk_before = ur4, temperature_4wk_before = tmed4, precipitation_4wk_before = chuva4),
  `S8 LIRAa annual AL` = Li$resumo_ano,   `S9 Positivity MD 2025` = S$pos_md25 %>% transmute(variable = recode(var, fase_col = "outbreak phase (week of collection)", dias_cat = "days from onset to collection",
                                                        faixa = "age group (years)", sexo = "sex", req_chik = "suspected disease on the request"), level = nivel,
                                                        tests = exames, detectable = detect, positivity_pct = pos, ci_low = pmax(pos_lo, 0), ci_high = pos_hi,
                                                        p_value = S$p_pos_md25[var]),
  `S10 Logistic detection MD` = data.frame(term = rownames(S$glm_det), odds_ratio = S$glm_det[, 1], ci_low = S$glm_det[, 2], ci_high = S$glm_det[, 3],
                                           p_value = S$glm_det[, 4], n = S$glm_det_n, check.names = FALSE),
  `S11 Positivity by municipality` = S$pos_mun25 %>% transmute(municipality_ibge6 = mun6, tests = exames, detectable = detect, positivity_pct = pos, rank = rank))
write_xlsx(esm, "Manuscrito/Supplementary/ESM_1.xlsx")
cat("Tabelas e ESM gravados\n"); for (n in names(T)) { cat("\n", n, "\n"); print(as.data.frame(T[[n]])) }

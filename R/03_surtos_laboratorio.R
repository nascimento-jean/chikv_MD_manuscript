# 03 - Serie historica, identificacao de surtos, perfil dos casos e RT-qPCR (GAL/LACEN-AL)
setwd(Sys.getenv("CHIKV_ROOT", getwd()))  # project root (see README)
suppressMessages({library(dplyr); library(tidyr); library(lubridate)})
out <- "Manuscrito/Resultados/"; MD6 <- "270470"
cs <- readRDS(paste0(out, "casos_semanais_AL.rds")); cal <- readRDS(paste0(out, "calendario_se.rds"))
ind <- readRDS(paste0(out, "casos_MD_individual.rds")); gal <- readRDS(paste0(out, "gal_AL.rds"))
R <- list()
set.seed(2025)  # p valores de Fisher com simulacao de Monte Carlo reprodutiveis

# ---------- serie de MD
md <- cs %>% filter(mun6 == MD6) %>% arrange(se_ini) %>% mutate(inc = casos / pop * 1e5)

# limiar iterativo: media + k DP da incidencia semanal fora dos episodios; episodio = >= 3 semanas acima, lacuna <= 1 semana
acha_ep <- function(inc, k, min_sem = 3, lacuna = 1) {
  fora <- rep(TRUE, length(inc))
  for (it in 1:50) {
    lim <- mean(inc[fora]) + k * sd(inc[fora]); acima <- inc > lim
    r <- rle(acima); fim <- cumsum(r$lengths); ini <- fim - r$lengths + 1
    # preenche lacunas curtas entre semanas acima
    for (j in seq_along(r$values)) if (!r$values[j] && r$lengths[j] <= lacuna && j > 1 && j < length(r$values)) acima[ini[j]:fim[j]] <- TRUE
    r <- rle(acima); fim <- cumsum(r$lengths); ini <- fim - r$lengths + 1
    ep <- integer(length(inc)); n <- 0
    # episodio: sequencia (lacunas de 1 semana preenchidas) com pelo menos min_sem semanas de fato acima do limiar
    for (j in seq_along(r$values)) if (r$values[j] && sum(inc[ini[j]:fim[j]] > lim) >= min_sem) { n <- n + 1; ep[ini[j]:fim[j]] <- n }
    novo <- ep == 0; if (identical(novo, fora)) break; fora <- novo }
  list(lim = lim, ep = ep, it = it) }
e2 <- acha_ep(md$inc, 2); e3 <- acha_ep(md$inc, 3)
md$ep2 <- e2$ep; md$ep3 <- e3$ep; md$lim2 <- e2$lim; md$lim3 <- e3$lim
cat("Limiar 2 DP:", round(e2$lim, 2), "/100 mil (iteracoes", e2$it, ") | 3 DP:", round(e3$lim, 2), "\n")
# sensibilidade 3: limiar de Poisson (percentil 97,5 do numero esperado de casos fora dos episodios)
lam <- mean(md$casos[md$ep2 == 0] / md$pop[md$ep2 == 0]) * md$pop
md$acima_pois <- md$casos > qpois(0.975, lam)

ep_tab <- function(epv, nome) {
  md %>% mutate(ep = epv) %>% filter(ep > 0) %>% group_by(ep) %>%
    summarise(criterio = nome, inicio = min(se_ini), fim = max(se_ini), ano_ini = first(ano_epi), se_ini_n = first(se), se_fim_n = last(se),
              ano_fim = last(ano_epi), semanas = n(), pico_data = se_ini[which.max(casos)], pico_se = se[which.max(casos)],
              pico_casos = max(casos), pico_inc = max(inc), casos = sum(casos), pop = round(mean(pop)), .groups = "drop") %>%
    mutate(ataque = casos / pop * 1e5) }
EP <- bind_rows(ep_tab(md$ep2, "media+2DP"), ep_tab(md$ep3, "media+3DP"))
print(as.data.frame(EP))
# casos do ano epidemico inteiro em cada episodio (2 DP) e fracao dentro do episodio
# taxa de crescimento r na fase ascendente: regressao quasi-Poisson de casos ~ semana entre a primeira semana do episodio e o pico
cresc <- lapply(split(md %>% filter(ep2 > 0), md$ep2[md$ep2 > 0]), function(d) {
  d <- d %>% filter(se_ini <= se_ini[which.max(casos)]); if (nrow(d) < 3) return(data.frame(r = NA, r_lo = NA, r_hi = NA, n_sem = nrow(d)))
  d$w <- seq_len(nrow(d)) - 1; f <- glm(casos ~ w, family = quasipoisson, data = d); ci <- confint.default(f)["w", ]
  data.frame(r = coef(f)["w"], r_lo = ci[1], r_hi = ci[2], n_sem = nrow(d)) })
cresc <- bind_rows(cresc, .id = "ep") %>% mutate(ep = as.integer(ep), dup_dias = 7 * log(2) / r, dup_lo = 7 * log(2) / r_hi, dup_hi = 7 * log(2) / r_lo)
EP2 <- EP %>% filter(criterio == "media+2DP") %>% left_join(cresc, by = "ep")
R$episodios <- EP2; R$episodios_sens <- EP; R$limiares <- c(lim2 = e2$lim, lim3 = e3$lim)
R$poisson_semanas <- md %>% filter(acima_pois) %>% count(ano_epi)
cat("Semanas acima do limiar de Poisson por ano:\n"); print(R$poisson_semanas)

# ---------- serie anual MD e AL
al <- cs %>% group_by(ano_epi, mun6) %>% summarise(casos = sum(casos), notif = sum(notificados), pop = first(pop), .groups = "drop")
anual <- al %>% group_by(ano_epi) %>% summarise(casos_AL = sum(casos), pop_AL = sum(pop), inc_AL = casos_AL / pop_AL * 1e5,
                                               mun_com_casos = sum(casos > 0), .groups = "drop") %>%
  left_join(al %>% filter(mun6 == MD6) %>% transmute(ano_epi, notif_MD = notif, casos_MD = casos, pop_MD = pop, inc_MD = casos / pop * 1e5), by = "ano_epi")
crit <- ind %>% filter(confirmado) %>% group_by(ano_epi) %>% summarise(lab_MD = sum(CRITERIO == "1", na.rm = TRUE), clin_MD = sum(CRITERIO == "2", na.rm = TRUE))
desc <- ind %>% group_by(ano_epi) %>% summarise(descartados_MD = sum(CLASSI_FIN %in% "5"), sem_class_MD = sum(is.na(CLASSI_FIN) | !CLASSI_FIN %in% c("5", "13")))
anual <- anual %>% left_join(crit, by = "ano_epi") %>% left_join(desc, by = "ano_epi") %>% mutate(across(c(lab_MD, clin_MD, descartados_MD, sem_class_MD), ~ coalesce(.x, 0L)),
  rank_MD = sapply(ano_epi, function(a) { x <- al %>% filter(ano_epi == a) %>% mutate(i = casos / pop); rank(-x$i, ties.method = "min")[x$mun6 == MD6] }))
R$anual <- anual; print(as.data.frame(anual))
R$inc_mun_2025 <- al %>% filter(ano_epi == 2025) %>% mutate(inc = casos / pop * 1e5)
R$inc_mun <- al %>% mutate(inc = casos / pop * 1e5)

# ---------- perfil dos casos confirmados nos anos epidemicos (2016, 2022, 2025)
anos_ep <- unique(EP2$ano_ini)
pf <- ind %>% filter(confirmado, ano_epi %in% anos_ep) %>% mutate(ano = factor(ano_epi),
  sexo_f = CS_SEXO == "F", faixa = cut(idade, c(-Inf, 14, 29, 44, 59, Inf), labels = c("0-14", "15-29", "30-44", "45-59", ">=60")))
sim <- function(v) ifelse(v %in% "1", 1, ifelse(v %in% "2", 0, NA))
sint <- c("FEBRE","ARTRALGIA","ARTRITE","MIALGIA","CEFALEIA","EXANTEMA","DOR_COSTAS","NAUSEA","VOMITO","CONJUNTVIT","DOR_RETRO")
como <- c("HIPERTENSA","DIABETES","RENAL","HEPATOPAT","HEMATOLOG","AUTO_IMUNE","ACIDO_PEPT")
for (v in c(sint, como)) pf[[v]] <- sim(pf[[v]])
pf$hosp <- sim(pf$HOSPITALIZ); pf$obito <- ifelse(pf$EVOLUCAO %in% "2", 1, ifelse(is.na(pf$EVOLUCAO), NA, 0)); pf$lab <- as.numeric(pf$CRITERIO == "1")
pf$cronica <- ifelse(pf$CLINC_CHIK %in% "2", 1, ifelse(pf$CLINC_CHIK %in% "1", 0, NA))
resumo_prop <- function(v) {
  t <- pf %>% group_by(ano) %>% summarise(n = sum(!is.na(.data[[v]])), k = sum(.data[[v]] == 1, na.rm = TRUE), .groups = "drop")
  tab <- table(pf$ano, pf[[v]]); p <- if (all(dim(tab) == c(length(anos_ep), 2))) suppressWarnings(chisq.test(tab)$p.value) else NA
  pfx <- if (all(dim(tab) == c(length(anos_ep), 2)) && any(suppressWarnings(chisq.test(tab)$expected) < 5)) fisher.test(tab, simulate.p.value = TRUE, B = 1e5)$p.value else p
  t %>% mutate(var = v, p = pfx) }
perf <- bind_rows(lapply(c("sexo_f", "lab", "hosp", "obito", sint, como), resumo_prop))
idade <- pf %>% group_by(ano) %>% summarise(n = sum(!is.na(idade)), med = median(idade, na.rm = TRUE), q1 = quantile(idade, .25, na.rm = TRUE), q3 = quantile(idade, .75, na.rm = TRUE))
p_idade <- kruskal.test(idade ~ ano, data = pf)$p.value
faixa <- pf %>% count(ano, faixa) %>% group_by(ano) %>% mutate(pct = 100 * n / sum(n)); p_faixa <- chisq.test(table(pf$ano, pf$faixa))$p.value
R$perfil <- perf; R$idade <- idade; R$p_idade <- p_idade; R$faixa <- faixa; R$p_faixa <- p_faixa
print(as.data.frame(perf)); print(idade); cat("p idade", p_idade, "p faixa", p_faixa, "\n")

# ---------- GAL / RT-qPCR
gal <- gal %>% mutate(det = resultado == "Detectável", valido = resultado %in% c("Detectável", "Não Detectável"))
# IC 95% de Wilson para proporcoes
wil <- function(k, n, z = 1.96) { p <- k / n; c0 <- p + z^2 / (2 * n); s <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)); d <- 1 + z^2 / n
  data.frame(pos = 100 * p, pos_lo = 100 * (c0 - s) / d, pos_hi = 100 * (c0 + s) / d) }
gal_ano <- gal %>% group_by(ano_col, md = mun6 == MD6) %>%
  summarise(exames = n(), validos = sum(valido), detect = sum(det),
            ct_med = median(ct[det & ct_valido]), ct_q1 = quantile(ct[det & ct_valido], .25), ct_q3 = quantile(ct[det & ct_valido], .75),
            dias_med = median(dias_col[det], na.rm = TRUE), .groups = "drop") %>%
  bind_cols(wil(.$detect, .$validos))
R$gal_ano <- gal_ano; print(as.data.frame(gal_ano))
# total AL por ano (MD + demais)
R$gal_ano_AL <- gal %>% group_by(ano_col) %>% summarise(validos = sum(valido), detect = sum(det), .groups = "drop") %>% bind_cols(wil(.$detect, .$validos))

# ---------- positividade 2025 (banco completo: detectaveis e nao detectaveis)
gv <- gal %>% filter(valido, ano_col == 2025) %>% mutate(md = mun6 == MD6)
pop25 <- cs %>% filter(ano_epi == 2025) %>% distinct(mun6, pop)
R$testagem25 <- gv %>% group_by(md) %>% summarise(exames = n(), detect = sum(det), mun = n_distinct(mun6), .groups = "drop") %>%
  mutate(pop = c(sum(pop25$pop[pop25$mun6 != MD6]), pop25$pop[pop25$mun6 == MD6]), exames_100mil = exames / pop * 1e5) %>% bind_cols(wil(.$detect, .$exames))
R$chi_md_outros <- chisq.test(table(gv$md, gv$det))
R$or_md_outros <- { t <- table(factor(gv$md, c(TRUE, FALSE)), factor(gv$det, c(TRUE, FALSE))); f <- fisher.test(t); c(or = unname(f$estimate), lo = f$conf.int[1], hi = f$conf.int[2], p = f$p.value) }
print(R$testagem25); print(R$or_md_outros)
# municipios com >= 30 exames em 2025: posicao de MD na positividade
pm <- gv %>% group_by(mun6) %>% summarise(exames = n(), detect = sum(det), .groups = "drop") %>% filter(exames >= 30) %>%
  mutate(pos = 100 * detect / exames, rank = rank(-pos, ties.method = "min"))
R$pos_mun25 <- pm; R$rank_pos_md <- c(rank = pm$rank[pm$mun6 == MD6], n_mun = nrow(pm), mun_det = n_distinct(gv$mun6[gv$det]), mun_test = n_distinct(gv$mun6))
print(R$rank_pos_md)
# positividade semanal (semana da coleta), MD e demais municipios
sem_pos <- gv %>% group_by(se_ini = se_col_ini, md) %>% summarise(exames = n(), detect = sum(det), .groups = "drop") %>%
  mutate(pos = 100 * detect / exames)
R$sem_pos <- sem_pos
# fases do surto de 2025 (episodio pelo SINAN): coleta antes, na ascensao, no pico (+2 sem), no declinio, depois
ep25 <- EP2 %>% filter(ano_ini == 2025)
fase_de <- function(s) factor(case_when(s < ep25$inicio ~ "Pre-epidemic", s < ep25$pico_data ~ "Ascending",
                                        s <= ep25$pico_data + 14 ~ "Peak", s <= ep25$fim ~ "Declining", TRUE ~ "Post-epidemic"),
                              levels = c("Pre-epidemic", "Ascending", "Peak", "Declining", "Post-epidemic"))
gmd <- gv %>% filter(md) %>% mutate(fase_col = fase_de(se_col_ini),
  dias_cat = cut(dias_col, c(-Inf, 1, 3, 5, Inf), labels = c("0-1", "2-3", "4-5", ">=6")),
  faixa = cut(idade, c(-Inf, 14, 29, 44, 59, Inf), labels = c("0-14", "15-29", "30-44", "45-59", ">=60")),
  req_chik = ifelse(agravo %in% "CHIKUNGUNYA", "CHIKV suspected", ifelse(agravo %in% "DENGUE", "DENV suspected", "Other")))
tab_pos <- function(v) gmd %>% filter(!is.na(.data[[v]])) %>% group_by(nivel = .data[[v]]) %>%
  summarise(exames = n(), detect = sum(det), .groups = "drop") %>% bind_cols(wil(.$detect, .$exames)) %>% mutate(var = v, nivel = as.character(nivel))
R$pos_md25 <- bind_rows(lapply(c("fase_col", "dias_cat", "faixa", "sexo", "req_chik"), tab_pos))
R$p_pos_md25 <- sapply(c("fase_col", "dias_cat", "faixa", "sexo", "req_chik"), function(v) { t <- table(gmd[[v]], gmd$det); t <- t[rowSums(t) > 0, , drop = FALSE]
  suppressWarnings(if (any(chisq.test(t)$expected < 5)) fisher.test(t, simulate.p.value = TRUE, B = 1e5)$p.value else chisq.test(t)$p.value) })
R$dias_falt_md25 <- c(sem_dias = sum(is.na(gmd$dias_col)), n = nrow(gmd))
print(as.data.frame(R$pos_md25)); print(R$p_pos_md25)
# regressao logistica da deteccao (MD 2025), coletas durante o surto (antes e depois: 0 detectaveis, separacao completa)
gl <- glm(det ~ fase_col + dias_cat + faixa + sexo, family = binomial,
          data = gmd %>% filter(!is.na(dias_cat), sexo != "Ignorado", fase_col %in% c("Ascending", "Peak", "Declining")) %>% droplevels())
R$glm_det <- cbind(or = exp(coef(gl)), exp(confint.default(gl)), p = summary(gl)$coefficients[, 4]); R$glm_det_n <- nobs(gl)
print(round(R$glm_det, 3)); cat("n glm:", nobs(gl), "\n")
# positividade semanal x casos confirmados (SINAN) em MD, por semana epidemiologica de 2025
sp <- md %>% filter(ano_epi == 2025) %>% select(se_ini, se, casos) %>% left_join(sem_pos %>% filter(md), by = "se_ini")
R$cor_pos_sinan <- cor.test(sp$casos[sp$exames >= 5], sp$pos[sp$exames >= 5], method = "spearman", exact = FALSE)
R$pos_max_md <- sem_pos %>% filter(md, exames >= 5) %>% slice_max(pos, n = 1, with_ties = FALSE)
cat("Spearman positividade semanal x casos SINAN (semanas com >=5 exames):", R$cor_pos_sinan$estimate, R$cor_pos_sinan$p.value, "\n")
g25 <- gal %>% filter(mun6 == MD6, ano_col == 2025, det)
# fases do surto de 2025 pela semana de inicio dos sintomas em relacao ao pico de casos confirmados (SINAN)
g25 <- g25 %>% mutate(fase = case_when(se_sint_ini < ep25$inicio ~ "Pre-epidemic", se_sint_ini < ep25$pico_data ~ "Ascending",
                                       se_sint_ini <= ep25$pico_data + 14 ~ "Peak", se_sint_ini <= ep25$fim ~ "Declining", TRUE ~ "Post-epidemic"))
ctf <- g25 %>% filter(ct_valido, !is.na(fase)) %>% group_by(fase) %>% summarise(n = n(), med = median(ct), q1 = quantile(ct, .25), q3 = quantile(ct, .75))
p_ct_fase <- kruskal.test(ct ~ fase, data = g25 %>% filter(ct_valido))$p.value
sp_ct_dias <- cor.test(g25$ct[g25$ct_valido], g25$dias_col[g25$ct_valido], method = "spearman", exact = FALSE)
sp_ct_idade <- cor.test(g25$ct[g25$ct_valido], g25$idade[g25$ct_valido], method = "spearman", exact = FALSE)
lm_ct <- lm(ct ~ dias_col + idade + sexo + fase, data = g25 %>% filter(ct_valido))
R$ct_fase <- ctf; R$p_ct_fase <- p_ct_fase; R$sp_ct_dias <- sp_ct_dias; R$sp_ct_idade <- sp_ct_idade; R$lm_ct <- summary(lm_ct)$coefficients
R$g25_resumo <- c(n = nrow(g25), n_ct = sum(g25$ct_valido), dias_med = median(g25$dias_col, na.rm = TRUE), dias_q1 = quantile(g25$dias_col, .25, na.rm = TRUE),
                  dias_q3 = quantile(g25$dias_col, .75, na.rm = TRUE), col_ate5 = mean(g25$dias_col <= 5, na.rm = TRUE), sem_sint = sum(is.na(g25$dt_sint)),
                  ct_med = median(g25$ct[g25$ct_valido]), ct_q1 = quantile(g25$ct[g25$ct_valido], .25), ct_q3 = quantile(g25$ct[g25$ct_valido], .75),
                  idade_med = median(g25$idade, na.rm = TRUE), fem = mean(g25$sexo == "Feminino"))
print(ctf); print(sp_ct_dias); print(R$g25_resumo); print(R$lm_ct)
# concordancia temporal: detectaveis do GAL x confirmados do SINAN por semana de inicio dos sintomas (2025)
sem_g <- g25 %>% count(se_ini = se_sint_ini, name = "gal_det")
sem25 <- md %>% filter(ano_epi == 2025) %>% select(se_ini, se, casos) %>% left_join(sem_g, by = "se_ini") %>% mutate(gal_det = coalesce(gal_det, 0L))
R$sem25 <- sem25; R$cor_gal_sinan <- cor.test(sem25$casos, sem25$gal_det, method = "spearman", exact = FALSE)
cat("Spearman GAL x SINAN (2025, semanal):", R$cor_gal_sinan$estimate, "\n")
# GAL 2024 em MD: exames negativos por mes (todos nao detectaveis)
R$gal_md_2024_mes <- gal %>% filter(mun6 == MD6, ano_col == 2024) %>% count(mes = month(dt_col))
# comparacao do Ct: MD 2025 x demais municipios de AL 2025, e AL 2022 x AL 2025
ctc <- gal %>% filter(det, ct_valido, ano_col %in% c(2022, 2024, 2025)) %>% mutate(grp = paste(ano_col, ifelse(mun6 == MD6, "MD", "outros")))
R$ct_grupos <- ctc %>% group_by(grp) %>% summarise(n = n(), med = median(ct), q1 = quantile(ct, .25), q3 = quantile(ct, .75))
R$w_md_outros_2025 <- wilcox.test(ct ~ mun6 == MD6, data = ctc %>% filter(ano_col == 2025))
R$w_2022_2025_AL <- wilcox.test(ct ~ ano_col, data = ctc %>% filter(ano_col %in% c(2022, 2025)))
print(R$ct_grupos); print(R$w_md_outros_2025$p.value); print(R$w_2022_2025_AL$p.value)
R$gmd_resumo <- gmd %>% count(fase_col, dias_cat, det)
R$g25 <- g25 %>% select(se_sint_ini, se_col_ini, dias_col, ct, ct_valido, fase, idade, sexo)
R$md <- md
saveRDS(R, paste0(out, "resultados_surtos_lab.rds"))

# 05 - LIRAa/LIA (indice de infestacao predial, IIP) e chikungunya: Marechal Deodoro e painel de Alagoas
setwd(Sys.getenv("CHIKV_ROOT", getwd()))  # project root (see README)
suppressMessages({library(dplyr); library(tidyr); library(fixest)})
out <- "Manuscrito/Resultados/"; MD6 <- "270470"
li <- readRDS(paste0(out, "liraa_long.rds")); cs <- readRDS(paste0(out, "casos_semanais_AL.rds")); cl <- readRDS(paste0(out, "clima_semanal_AL.rds"))
R <- list()
li <- li %>% mutate(classe = cut(iip, c(-Inf, 0.999, 3.999, Inf), labels = c("Satisfatório", "Alerta", "Risco")),
                    ini_aprox = is.na(ini) & !is.na(fim), ini = if_else(is.na(ini) & !is.na(fim), fim - 20, ini))
R$classes_ano <- li %>% filter(!is.na(iip)) %>% count(ano, classe) %>% group_by(ano) %>% mutate(pct = 100 * n / sum(n))
R$resumo_ano <- li %>% filter(!is.na(iip)) %>% group_by(ano) %>% summarise(n = n(), med = median(iip), q1 = quantile(iip, .25), q3 = quantile(iip, .75), risco = sum(iip >= 4))
R$md <- li %>% filter(mun6 == MD6) %>% select(ano, ciclo, ini, fim, ini_aprox, iip, classe)
print(R$resumo_ano); print(as.data.frame(R$md))

# casos antes e depois de cada ciclo
soma_jan <- function(m, d0, a, b) { if (is.na(d0)) return(NA_real_); x <- cs$casos[cs$mun6 == m & cs$se_ini >= d0 + 7 * a & cs$se_ini < d0 + 7 * b]
  if (length(x) < (b - a)) NA_real_ else sum(x) }
cs <- cs %>% arrange(mun6, se_ini)
idx <- split(seq_len(nrow(cs)), cs$mun6)
soma_rapida <- function(m, d0, a, b) { if (is.na(d0) || is.na(m)) return(NA_real_); k <- idx[[m]]; s <- cs$se_ini[k]
  sel <- s >= d0 + 7 * a & s < d0 + 7 * b; if (sum(sel) < (b - a)) NA_real_ else sum(cs$casos[k][sel]) }
fim_sem <- function(d) d - as.POSIXlt(d)$wday + 7   # domingo seguinte ao fim do ciclo
ini_sem <- function(d) d - as.POSIXlt(d)$wday        # domingo da semana do inicio
pl <- li %>% filter(!is.na(iip), ano %in% 2021:2025, !is.na(fim)) %>% rowwise() %>%
  mutate(d_fim = fim_sem(fim), d_ini = ini_sem(ini),
         pos1_4 = soma_rapida(mun6, d_fim, 0, 4), pos1_8 = soma_rapida(mun6, d_fim, 0, 8), pos5_8 = soma_rapida(mun6, d_fim, 4, 8),
         pre4 = soma_rapida(mun6, d_ini, -4, 0)) %>% ungroup() %>%
  left_join(cs %>% distinct(mun6, ano_epi, pop), by = c("mun6", "ano" = "ano_epi"))
# clima nas 4 semanas antes do inicio do ciclo
clk <- split(seq_len(nrow(cl)), cl$mun6)
clima_pre <- function(m, d0, v) { k <- clk[[m]]; s <- cl$se_ini[k]; sel <- s >= d0 - 28 & s < d0; mean(cl[[v]][k][sel]) }
pl <- pl %>% rowwise() %>% mutate(tmed4 = clima_pre(mun6, d_ini, "tmed"), ur4 = clima_pre(mun6, d_ini, "ur"), chuva4 = clima_pre(mun6, d_ini, "chuva") * 7) %>% ungroup()
pl <- pl %>% mutate(lpre = log(pre4 + 1), lpop8 = log(pop * 8 / 52), ciclo_id = paste(ano, ciclo))
R$painel_n <- pl %>% summarise(obs = n(), obs_2022_2025 = sum(ano >= 2022), municipios = n_distinct(mun6))

# MD: correlacao de Spearman entre IIP e casos depois do ciclo (2022-2025; com 2021 como sensibilidade)
mdp <- pl %>% filter(mun6 == MD6)
sp <- function(dd, y) { t <- suppressWarnings(cor.test(dd$iip, dd[[y]], method = "spearman", exact = FALSE)); data.frame(y = y, n = sum(!is.na(dd[[y]])), rho = t$estimate, p = t$p.value) }
R$md_spear <- bind_rows(lapply(c("pos1_4", "pos5_8", "pos1_8"), function(y) bind_rows(sp(mdp %>% filter(ano >= 2022), y) %>% mutate(periodo = "2022-2025"),
                                                                              sp(mdp, y) %>% mutate(periodo = "2021-2025"))))
R$md_ciclos <- mdp %>% select(ano, ciclo, ini, fim, ini_aprox, iip, classe, pre4, pos1_4, pos5_8, ur4, tmed4, chuva4)
print(R$md_spear); print(as.data.frame(R$md_ciclos))

# Painel: Poisson com efeitos fixos de municipio e de ciclo (ano x ciclo); erro-padrao agrupado por municipio
pp <- pl %>% filter(ano >= 2022, !is.na(pos1_8), !is.na(pre4))
m <- list(
  A = fepois(pos1_8 ~ iip | mun6 + ciclo_id, data = pp, offset = ~ lpop8, cluster = ~ mun6),
  B = fepois(pos1_8 ~ iip + lpre | mun6 + ciclo_id, data = pp, offset = ~ lpop8, cluster = ~ mun6),
  C = fepois(pos1_8 ~ classe + lpre | mun6 + ciclo_id, data = pp, offset = ~ lpop8, cluster = ~ mun6),
  D = fepois(pos1_8 ~ iip + lpre | mun6 + ciclo_id, data = pl %>% filter(!is.na(pos1_8), !is.na(pre4)), offset = ~ lpop8, cluster = ~ mun6),
  E1 = fepois(pos1_4 ~ iip + lpre | mun6 + ciclo_id, data = pp, offset = ~ lpop8, cluster = ~ mun6),
  E2 = fepois(pos5_8 ~ iip + lpre | mun6 + ciclo_id, data = pp, offset = ~ lpop8, cluster = ~ mun6))
tid <- function(x, nm) { ct <- coeftable(x); ci <- confint(x); data.frame(mod = nm, termo = rownames(ct), rr = exp(ct[, 1]), lo = exp(ci[, 1]), hi = exp(ci[, 2]), p = ct[, 4], n = nobs(x)) }
R$painel_iip <- bind_rows(mapply(tid, m, names(m), SIMPLIFY = FALSE)); print(R$painel_iip)
# clima anterior e IIP (linear, efeitos fixos de municipio e ciclo)
R$clima_iip <- tid(feols(iip ~ scale(tmed4) + scale(ur4) + scale(chuva4) | mun6 + ciclo_id, data = pp, cluster = ~ mun6), "clima_iip") %>%
  mutate(across(c(rr, lo, hi), log)) # coeficientes lineares (pontos percentuais de IIP por 1 DP)
print(R$clima_iip)
# correlacao entre o IIP medio de 2022-2024 e a incidencia de 2025 entre municipios
inc25 <- cs %>% filter(ano_epi == 2025) %>% group_by(mun6) %>% summarise(inc = sum(casos) / first(pop) * 1e5)
iipm <- li %>% filter(ano %in% 2022:2024, !is.na(iip)) %>% group_by(mun6) %>% summarise(iip_med = mean(iip))
iip25 <- li %>% filter(ano == 2025, !is.na(iip)) %>% group_by(mun6) %>% summarise(iip25 = mean(iip), iip25max = max(iip))
x <- inc25 %>% left_join(iipm, by = "mun6") %>% left_join(iip25, by = "mun6")
R$cor_mun <- bind_rows(lapply(c("iip_med", "iip25", "iip25max"), function(v) { t <- cor.test(x[[v]], x$inc, method = "spearman", exact = FALSE); data.frame(v = v, rho = t$estimate, p = t$p.value, n = sum(!is.na(x[[v]]))) }))
R$mun_x <- x; print(R$cor_mun)
saveRDS(R, paste0(out, "resultados_liraa.rds"))

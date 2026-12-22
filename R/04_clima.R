# 04 - Clima (ERA5-Land) e casos de chikungunya: Marechal Deodoro (serie) e Alagoas (painel de 102 municipios)
setwd(Sys.getenv("CHIKV_ROOT", getwd()))  # project root (see README)
suppressMessages({library(dplyr); library(tidyr); library(dlnm); library(mgcv); library(fixest); library(splines)})
out <- "Manuscrito/Resultados/"; MD6 <- "270470"
S <- readRDS(paste0(out, "resultados_surtos_lab.rds")); md <- S$md; EP <- S$episodios
cl <- readRDS(paste0(out, "clima_semanal_AL.rds")); cs <- readRDS(paste0(out, "casos_semanais_AL.rds"))
R <- list(); L <- 12; vars <- c(tmed = "Temperatura média", ur = "Umidade relativa", chuva = "Precipitação")

# ---------- serie de MD com clima (inclui 12 semanas antes de 2015 para as defasagens)
cmd <- cl %>% filter(mun6 == MD6) %>% arrange(se_ini) %>% select(se_ini, tmed, tmin, tmax, ur, chuva)
d <- cmd %>% left_join(md %>% select(se_ini, ano_epi, se, casos, pop, ep2), by = "se_ini")
sds <- sapply(d %>% filter(!is.na(casos)) %>% select(tmed, ur, chuva), sd); mus <- sapply(d %>% filter(!is.na(casos)) %>% select(tmed, ur, chuva), mean)
R$clima_desc <- d %>% filter(!is.na(casos)) %>% summarise(across(c(tmed, tmin, tmax, ur, chuva), list(m = mean, dp = sd, min = min, max = max)))
R$clima_mensal <- d %>% filter(!is.na(casos)) %>% mutate(mes = as.integer(format(se_ini + 3, "%m"))) %>% group_by(mes) %>%
  summarise(tmed = mean(tmed), ur = mean(ur), chuva = mean(chuva), casos = sum(casos))
R$clima_anual <- d %>% filter(!is.na(casos)) %>% group_by(ano_epi) %>% summarise(tmed = mean(tmed), ur = mean(ur), chuva = sum(chuva), casos = sum(casos))
R$sds <- sds; R$mus <- mus; print(R$clima_desc); print(R$clima_anual)
R$cor_clima <- cor(d %>% select(tmed, ur, chuva), method = "spearman")

# ---------- anomalias climaticas antes do inicio e do pico de cada surto (escore z em relacao a mesma SE dos demais anos)
dz <- d %>% filter(!is.na(se)) %>% group_by(se) %>% mutate(across(c(tmed, ur, chuva), list(z = ~ (.x - mean(.x)) / sd(.x)))) %>% ungroup()
anom <- function(ref, nome) bind_rows(lapply(seq_len(nrow(EP)), function(i) {
  r0 <- which(dz$se_ini == EP[[ref]][i]); bind_rows(lapply(list(`1-4` = 1:4, `5-8` = 5:8, `9-12` = 9:12), function(k) {
    w <- dz[r0 - k, ]; data.frame(tmed = mean(w$tmed_z), ur = mean(w$ur_z), chuva = mean(w$chuva_z), tmed_abs = mean(w$tmed), ur_abs = mean(w$ur), chuva_abs = sum(w$chuva)) }), .id = "janela") %>%
    mutate(ano = EP$ano_ini[i], referencia = nome) }))
R$anomalias <- bind_rows(anom("inicio", "inicio"), anom("pico_data", "pico")); print(R$anomalias)

# ---------- DLNM em MD: binomial negativa (GAM), defasagem 0-12 semanas, exposicao linear padronizada
d <- d %>% mutate(across(c(tmed, ur, chuva), ~ (.x - mus[cur_column()]) / sds[cur_column()], .names = "{.col}_s"), lcasos1 = log(lag(casos) + 1), lpop = log(pop))
cbs <- lapply(c("tmed", "ur", "chuva"), function(v) crossbasis(d[[paste0(v, "_s")]], lag = L, argvar = list(fun = "lin"), arglag = list(fun = "ns", df = 3)))
names(cbs) <- c("tmed", "ur", "chuva")
dm <- d %>% filter(!is.na(casos)); idx <- which(!is.na(d$casos))
ajusta_md <- function(v, esp) {
  cb <- cbs[[v]][idx, , drop = FALSE]; attributes(cb)[c("df","range","lag","argvar","arglag","class")] <- attributes(cbs[[v]])[c("df","range","lag","argvar","arglag","class")]
  dd <- dm; dd$cb <- cb; dd$fano <- factor(dd$ano_epi)
  f <- switch(esp, I = casos ~ cb + s(se, bs = "cc", k = 8) + offset(lpop),
                   II = casos ~ cb + s(se, bs = "cc", k = 8) + fano + offset(lpop),
                   III = casos ~ cb + s(se, bs = "cc", k = 8) + fano + lcasos1 + offset(lpop))
  m <- gam(f, family = nb(), data = dd, method = "REML")
  cp <- crosspred(cb, m, at = 1, cen = 0, cumul = TRUE)
  list(m = m, cp = cp, res = data.frame(var = v, esp = esp, rr = cp$allRRfit[1], lo = cp$allRRlow[1], hi = cp$allRRhigh[1],
       n = nrow(dd), aic = AIC(m), dev_expl = summary(m)$dev.expl)) }
MDm <- list(); for (v in names(cbs)) for (e in c("I", "II", "III")) MDm[[paste(v, e)]] <- ajusta_md(v, e)
R$md_dlnm <- bind_rows(lapply(MDm, `[[`, "res")); print(R$md_dlnm)
R$md_lag <- bind_rows(lapply(names(MDm), function(k) { cp <- MDm[[k]]$cp
  data.frame(mod = k, lag = 0:L, rr = cp$matRRfit[1, ], lo = cp$matRRlow[1, ], hi = cp$matRRhigh[1, ]) }))
# validacao cruzada deixando um ano de fora (especificacao II): log-verossimilhanca preditiva relativa ao modelo so com sazonalidade
cv <- function(v) bind_rows(lapply(2016:2025, function(a) {
  cb <- cbs[[v]][idx, , drop = FALSE]; dd <- dm; dd$cb <- cb; tr <- dd$ano_epi != a
  m1 <- gam(casos ~ cb + s(se, bs = "cc", k = 8) + offset(lpop), family = nb(), data = dd[tr, ], method = "REML")
  m0 <- gam(casos ~ s(se, bs = "cc", k = 8) + offset(lpop), family = nb(), data = dd[tr, ], method = "REML")
  te <- dd[!tr, ]; mu1 <- predict(m1, te, type = "response"); mu0 <- predict(m0, te, type = "response")
  data.frame(var = v, ano = a, ll1 = sum(dnbinom(te$casos, size = m1$family$getTheta(TRUE), mu = mu1, log = TRUE)),
             ll0 = sum(dnbinom(te$casos, size = m0$family$getTheta(TRUE), mu = mu0, log = TRUE)), obs = sum(te$casos), prev1 = sum(mu1), prev0 = sum(mu0)) }))
R$md_cv <- bind_rows(lapply(names(cbs), cv)) %>% mutate(dll = ll1 - ll0); print(R$md_cv %>% group_by(var) %>% summarise(dll = sum(dll), anos_melhor = sum(dll > 0)))

# ---------- painel de Alagoas: Poisson com efeitos fixos (fixest), 102 municipios
p <- cl %>% select(mun6, se_ini, tmed, ur, chuva) %>% arrange(mun6, se_ini) %>%
  left_join(cs %>% select(mun6, se_ini, ano_epi, se, casos, pop), by = c("mun6", "se_ini"))
psd <- sapply(p %>% filter(!is.na(casos)) %>% select(tmed, ur, chuva), sd); pmu <- sapply(p %>% filter(!is.na(casos)) %>% select(tmed, ur, chuva), mean)
R$painel_sd <- psd; CBP <- list()
for (v in c("tmed", "ur", "chuva")) {
  cb <- crossbasis((p[[v]] - pmu[v]) / psd[v], lag = L, argvar = list(fun = "lin"), arglag = list(fun = "ns", df = 3), group = p$mun6)
  colnames(cb) <- paste0(v, "_cb", seq_len(ncol(cb))); CBP[[v]] <- cb; m_ <- unclass(cb); m_ <- matrix(m_, nrow = nrow(m_), dimnames = list(NULL, paste0(v, "_cb", seq_len(ncol(m_)))))
  p <- bind_cols(p, as.data.frame(m_)) }
p <- p %>% group_by(mun6) %>% mutate(lcasos1 = log(lag(casos) + 1)) %>% ungroup() %>% filter(!is.na(casos)) %>% mutate(lpop = log(pop))
cat("Painel: obs", nrow(p), "municipios", n_distinct(p$mun6), "\n")
ajusta_p <- function(v, esp) {
  cbn <- grep(paste0("^", v, "_cb"), names(p), value = TRUE); rhs <- paste(cbn, collapse = " + ")
  f <- switch(esp, A = paste("casos ~", rhs, "| mun6 + ano_epi + se"), B = paste("casos ~", rhs, "| mun6^ano_epi + se"),
                   C = paste("casos ~", rhs, "+ lcasos1 | mun6 + ano_epi + se"))
  m <- fepois(as.formula(f), data = p, offset = ~ lpop, cluster = ~ mun6)
  cf <- coef(m)[cbn]; vc <- vcov(m)[cbn, cbn]; cbt <- CBP[[v]]; names(cf) <- colnames(vc) <- rownames(vc) <- colnames(cbt)
  cp <- crosspred(cbt, coef = cf, vcov = vc, model.link = "log", at = 1, cen = 0, cumul = TRUE)
  list(res = data.frame(var = v, esp = esp, rr = cp$allRRfit[1], lo = cp$allRRlow[1], hi = cp$allRRhigh[1], n = nobs(m)),
       lag = data.frame(mod = paste(v, esp), lag = 0:L, rr = cp$matRRfit[1, ], lo = cp$matRRlow[1, ], hi = cp$matRRhigh[1, ])) }
PA <- list(); for (v in c("tmed", "ur", "chuva")) for (e in c("A", "B", "C")) PA[[paste(v, e)]] <- tryCatch(ajusta_p(v, e), error = function(err) { cat("erro", v, e, conditionMessage(err), "\n"); NULL })
R$painel <- bind_rows(lapply(PA, `[[`, "res")); R$painel_lag <- bind_rows(lapply(PA, `[[`, "lag")); print(R$painel)
saveRDS(R, paste0(out, "resultados_clima.rds"))

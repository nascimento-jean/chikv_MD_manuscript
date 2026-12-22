# 06 - Figuras do manuscrito (em ingles): TIFF 600 dpi (LZW), PDF vetorial e PNG 300 dpi; 174 mm de largura; Arial
setwd(Sys.getenv("CHIKV_ROOT", getwd()))  # project root (see README)
invisible(Sys.setlocale("LC_TIME", "C"))
suppressMessages({library(dplyr); library(tidyr); library(ggplot2); library(patchwork); library(sf); library(ragg); library(scales)})
out <- "Manuscrito/Resultados/"; fig <- "Manuscrito/Figures/"; MD6 <- "270470"
S <- readRDS(paste0(out, "resultados_surtos_lab.rds")); C <- readRDS(paste0(out, "resultados_clima.rds")); Li <- readRDS(paste0(out, "resultados_liraa.rds"))
cl <- readRDS(paste0(out, "clima_semanal_AL.rds")); lil <- readRDS(paste0(out, "liraa_long.rds"))
BLUE <- "#257de0"; ORANGE <- "#f47230"; AQUA <- "#00b894"; GREY <- "#8c8c8c"; INK <- "#191919"; INK2 <- "#666666"
th <- theme_classic(base_size = 8, base_family = "Arial") +
  theme(axis.line = element_line(linewidth = 0.3, colour = INK2), axis.ticks = element_line(linewidth = 0.3, colour = INK2),
        axis.text = element_text(colour = INK), panel.grid.major.y = element_line(linewidth = 0.2, colour = "#e6e6e6"),
        plot.tag = element_text(face = "bold", size = 9), legend.key.size = unit(3, "mm"), legend.title = element_text(size = 7.5),
        legend.text = element_text(size = 7.5), strip.background = element_blank(), strip.text = element_text(face = "bold", size = 7.5, hjust = 0))
salva <- function(p, nome, h) {
  ggsave(paste0(fig, nome, ".tiff"), p, device = agg_tiff, width = 174, height = h, units = "mm", dpi = 600, compression = "lzw")
  ggsave(paste0(fig, nome, ".png"), p, device = agg_png, width = 174, height = h, units = "mm", dpi = 300)
  ggsave(paste0(fig, nome, ".pdf"), p, device = cairo_pdf, width = 174 / 25.4, height = h / 25.4) }
EP <- S$episodios; md <- S$md
sombra <- geom_rect(data = EP, aes(xmin = inicio, xmax = fim + 6, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#fde3d6", alpha = 0.7)

# ---------- Fig 1: area de estudo e incidencia
mal <- readRDS("Dados_externos/Malha_AL/municipios_AL.rds") %>% mutate(cod6 = as.character(cod6)) %>%
  left_join(S$inc_mun_2025 %>% select(cod6 = mun6, inc), by = "cod6")
br <- c(0, 10, 50, 100, 500, Inf); lab <- c("0", "0.1-10", "10-50", "50-100", "100-500", ">500")
mal$cls <- cut(mal$inc, c(-Inf, 0, 10, 50, 100, 500, Inf), labels = lab)
seqblue <- c("#f2f2f2", "#d6e6f9", "#a6c9f1", "#6aa4e8", "#2d7ad8", "#0b4a99")
mdc <- mal %>% filter(cod6 == MD6); cen <- st_coordinates(st_centroid(st_geometry(mdc)))
f1a <- ggplot(mal) + geom_sf(aes(fill = cls), colour = "white", linewidth = 0.15) +
  geom_sf(data = mdc, fill = NA, colour = INK, linewidth = 0.6) +
  annotate("text", x = cen[1] + 0.35, y = cen[2] - 0.32, label = "Marechal\nDeodoro", size = 2.5, family = "Arial", hjust = 0, lineheight = 0.9) +
  annotate("segment", x = cen[1] + 0.33, xend = cen[1] + 0.03, y = cen[2] - 0.25, yend = cen[2] - 0.02, linewidth = 0.3, colour = INK) +
  scale_fill_manual(values = seqblue, drop = FALSE, name = "Incidence 2025\n(cases/100,000)") +
  coord_sf(expand = FALSE) + th + theme(axis.line = element_blank(), axis.text = element_text(size = 6), axis.ticks = element_blank(),
                                         panel.grid.major.y = element_blank(), legend.position = "bottom") +
  guides(fill = guide_legend(nrow = 1, title.position = "top"))
an <- S$anual %>% select(ano_epi, `Marechal Deodoro` = inc_MD, Alagoas = inc_AL) %>% pivot_longer(-ano_epi)
f1b <- ggplot(an, aes(factor(ano_epi), value, fill = name)) + geom_col(position = position_dodge(0.8), width = 0.75, colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = c(`Marechal Deodoro` = BLUE, Alagoas = ORANGE), name = NULL) +
  scale_y_continuous(expand = expansion(c(0, 0.05)), labels = label_comma()) +
  labs(x = "Year", y = "Confirmed cases per 100,000") + th + theme(legend.position = c(0.3, 0.85), axis.text.x = element_text(angle = 45, hjust = 1))
salva(f1a + f1b + plot_layout(widths = c(1.25, 1)) + plot_annotation(tag_levels = "a"), "Fig1", 85)

# ---------- Fig 2: serie semanal 2015-2025 com limiar e surtos
f2a <- ggplot(md, aes(se_ini, inc)) + sombra + geom_col(fill = BLUE, width = 6) +
  geom_hline(yintercept = S$limiares["lim2"], linetype = "dashed", linewidth = 0.3, colour = INK) +
  geom_text(data = EP, aes(x = inicio + (fim - inicio) / 2, y = 175, label = ano_ini), inherit.aes = FALSE, size = 2.6, family = "Arial", fontface = "bold") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = expansion(c(0.01, 0.01))) +
  scale_y_continuous(expand = expansion(c(0, 0.05)), limits = c(0, 180)) +
  labs(x = "Week of symptom onset", y = "Confirmed cases per 100,000") + th
ep_w <- md %>% filter(ep2 > 0) %>% group_by(ep2) %>% mutate(sem = row_number(), ano = factor(first(ano_epi))) %>% ungroup()
f2b <- ggplot(ep_w, aes(sem, inc, colour = ano)) + geom_line(linewidth = 0.6) + geom_point(size = 0.9) +
  scale_colour_manual(values = c(`2016` = ORANGE, `2022` = AQUA, `2025` = BLUE), name = "Outbreak") +
  labs(x = "Week since outbreak onset", y = "Confirmed cases per 100,000") + th + theme(legend.position = c(0.15, 0.75))
salva(f2a / f2b + plot_layout(heights = c(1, 1)) + plot_annotation(tag_levels = "a"), "Fig2", 120)

# ---------- Fig 3: 2025 - RT-qPCR (detectaveis e nao detectaveis), positividade e Ct
ep25 <- EP %>% filter(ano_ini == 2025)
faixa25 <- annotate("rect", xmin = ep25$inicio, xmax = ep25$fim + 6, ymin = -Inf, ymax = Inf, fill = "#fde3d6", alpha = 0.7)
xdat <- scale_x_date(date_breaks = "1 month", date_labels = "%b", limits = as.Date(c("2024-12-29", "2025-12-28")), expand = expansion(c(0.01, 0.01)))
sp <- S$sem_pos %>% filter(md) %>% mutate(nd = exames - detect) %>% select(se_ini, Detectable = detect, `Not detectable` = nd) %>%
  pivot_longer(-se_ini) %>% mutate(name = factor(name, c("Not detectable", "Detectable")))
sin <- S$sem25 %>% filter(se <= 53) %>% transmute(se_ini, casos, lab = "Confirmed cases (SINAN, week of onset)")
f3a <- ggplot() + faixa25 +
  geom_col(data = sp, aes(se_ini + 3, value, fill = name), width = 5.5, colour = "white", linewidth = 0.15) +
  geom_line(data = sin, aes(se_ini + 3, casos, colour = lab), linewidth = 0.6) +
  scale_fill_manual(values = c(Detectable = BLUE, `Not detectable` = "#c9c9c9"), name = "RT-qPCR, MD (week of collection)") +
  scale_colour_manual(values = ORANGE, name = NULL) + xdat + scale_y_continuous(expand = expansion(c(0, 0.05))) +
  labs(x = NULL, y = "Number per week") + th + theme(legend.position = c(0.2, 0.72), legend.spacing.y = unit(0.5, "mm"))
pw <- S$sem_pos %>% complete(se_ini = seq(min(se_ini), max(se_ini), by = "week"), md, fill = list(exames = 0L, detect = 0L)) %>%
  mutate(pos = ifelse(exames >= 5, 100 * detect / exames, NA), grp = ifelse(md, "Marechal Deodoro", "Other municipalities of Alagoas"))
f3b <- ggplot(pw, aes(se_ini + 3, pos, colour = grp)) + faixa25 + geom_line(linewidth = 0.6) + geom_point(size = 0.8) +
  scale_colour_manual(values = c(`Marechal Deodoro` = BLUE, `Other municipalities of Alagoas` = ORANGE), name = NULL) +
  xdat + scale_y_continuous(limits = c(0, 100), expand = expansion(c(0, 0.02))) +
  labs(x = "Week (2025)", y = "RT-qPCR positivity (%)\n(weeks with >=5 tests)") + th + theme(legend.position = c(0.84, 0.88))
pp <- S$pos_md25
pd <- pp %>% filter(var == "dias_cat") %>% mutate(nivel = factor(nivel, c("0-1", "2-3", "4-5", ">=6")))
f3c <- ggplot(pd, aes(nivel, pos)) + geom_pointrange(aes(ymin = pos_lo, ymax = pmin(pos_hi, 100)), colour = BLUE, size = 0.25, linewidth = 0.5) +
  geom_text(aes(y = 4, label = paste0("n=", exames)), size = 2.2, family = "Arial", colour = INK2) +
  scale_y_continuous(limits = c(0, 100)) + labs(x = "Days from onset to collection", y = "Positivity (%, 95% CI)") + th
pf <- pp %>% filter(var == "fase_col", nivel != "Pre-epidemic") %>% mutate(nivel = factor(nivel, c("Ascending", "Peak", "Declining", "Post-epidemic"), c("Ascending", "Peak", "Declining", "Post")))
f3d <- ggplot(pf, aes(nivel, pos)) + geom_pointrange(aes(ymin = pmax(pos_lo, 0), ymax = pos_hi), colour = BLUE, size = 0.25, linewidth = 0.5) +
  geom_text(aes(y = 96, label = paste0("n=", exames)), size = 2.2, family = "Arial", colour = INK2) +
  scale_y_continuous(limits = c(0, 100)) + labs(x = "Outbreak phase (collection)", y = "Positivity (%, 95% CI)") + th
# painel do Ct removido a pedido do autor (22/12/2026): Ct indisponivel em todos os anos
salva(f3a / f3b / (f3c + f3d + plot_layout(widths = c(1, 1))) + plot_layout(heights = c(1, 0.9, 1)) +
        plot_annotation(tag_levels = "a"), "Fig3", 165)

# ---------- Fig 4: clima semanal em MD e anomalias antes dos surtos
cmd <- cl %>% filter(mun6 == MD6, se_ini >= as.Date("2015-01-04"), se_ini <= as.Date("2025-12-28")) %>%
  select(se_ini, `Mean temperature (°C)` = tmed, `Relative humidity (%)` = ur, `Precipitation (mm/week)` = chuva) %>% pivot_longer(-se_ini) %>%
  mutate(name = factor(name, levels = c("Mean temperature (°C)", "Relative humidity (%)", "Precipitation (mm/week)")))
f4a <- ggplot(cmd, aes(se_ini, value, colour = name)) + sombra + geom_line(linewidth = 0.3) +
  facet_wrap(~ name, ncol = 1, scales = "free_y", strip.position = "top") + scale_colour_manual(values = c(ORANGE, BLUE, AQUA), guide = "none") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = expansion(c(0.01, 0.01))) + labs(x = NULL, y = NULL) + th
an <- C$anomalias %>% filter(referencia == "inicio") %>% select(ano, janela, tmed, ur, chuva) %>% pivot_longer(c(tmed, ur, chuva)) %>%
  mutate(name = factor(recode(name, tmed = "Temperature", ur = "Humidity", chuva = "Precipitation"), levels = c("Temperature", "Humidity", "Precipitation")),
         janela = factor(paste(janela, "wk"), levels = c("9-12 wk", "5-8 wk", "1-4 wk")))
f4b <- ggplot(an, aes(janela, factor(ano), fill = value)) + geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.1f", value)), size = 2.4, family = "Arial") + facet_wrap(~ name, nrow = 1) +
  scale_fill_gradient2(low = BLUE, mid = "#f2f2f2", high = "#e0461e", midpoint = 0, limits = c(-1.5, 1.5), oob = squish, name = "Anomaly\n(z-score)") +
  labs(x = "Window before outbreak onset", y = "Outbreak") + th + theme(axis.line = element_blank(), axis.ticks = element_blank(), panel.grid.major.y = element_blank())
salva(f4a / f4b + plot_layout(heights = c(2.2, 1)) + plot_annotation(tag_levels = "a"), "Fig4", 150)

# ---------- Fig 5: curvas defasagem-resposta (MD especificacao II; painel especificacao A)
lg <- bind_rows(C$md_lag %>% filter(grepl(" II$", mod)) %>% mutate(fonte = "Marechal Deodoro (time series)"),
                C$painel_lag %>% filter(grepl(" A$", mod)) %>% mutate(fonte = "Alagoas (102-municipality panel)")) %>%
  mutate(var = factor(recode(sub(" .*", "", mod), tmed = "Mean temperature", ur = "Relative humidity", chuva = "Precipitation"),
                      levels = c("Mean temperature", "Relative humidity", "Precipitation")),
         fonte = factor(fonte, levels = c("Marechal Deodoro (time series)", "Alagoas (102-municipality panel)")))
f5 <- ggplot(lg, aes(lag, rr)) + geom_hline(yintercept = 1, linewidth = 0.3, colour = INK2) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#a6c9f1", alpha = 0.7) + geom_line(colour = BLUE, linewidth = 0.6) +
  facet_grid(fonte ~ var, scales = "free_y") + scale_y_log10() + scale_x_continuous(breaks = seq(0, 12, 2)) +
  labs(x = "Lag (weeks)", y = "Rate ratio per 1 SD increase (log scale)") + th + theme(strip.text.y = element_text(size = 6.5, angle = 270, hjust = 0.5))
salva(f5, "Fig5", 100)

# ---------- Fig 6: LIRAa
mdl <- Li$md %>% filter(!is.na(iip), !is.na(fim)) %>% mutate(data = ini + (fim - ini) / 2)
mdw <- md %>% filter(se_ini >= as.Date("2021-01-01"))
xl <- scale_x_date(date_breaks = "1 year", date_labels = "%Y", limits = as.Date(c("2021-01-01", "2026-10-15")), expand = c(0, 0))
f6a <- ggplot() +
  annotate("rect", xmin = as.Date("2021-01-01"), xmax = as.Date("2026-10-15"), ymin = 1, ymax = 4, fill = "#fff1c7", alpha = 0.7) +
  annotate("rect", xmin = as.Date("2021-01-01"), xmax = as.Date("2026-10-15"), ymin = 4, ymax = 7, fill = "#fde3d6", alpha = 0.7) +
  geom_line(data = mdl, aes(data, iip), colour = BLUE, linewidth = 0.5) + geom_point(data = mdl, aes(data, iip), colour = BLUE, size = 1.4) +
  annotate("text", x = as.Date("2021-02-01"), y = c(0.5, 2.5, 5.5), label = c("Satisfactory", "Alert", "Risk"), hjust = 0, size = 2.3, family = "Arial", colour = INK2) +
  scale_y_continuous(limits = c(0, 7), expand = c(0, 0)) + xl + labs(x = NULL, y = "Building infestation\nindex (%)") + th
f6b <- ggplot(mdw, aes(se_ini, casos)) + geom_col(fill = BLUE, width = 6) + xl + scale_y_continuous(expand = expansion(c(0, 0.05))) +
  labs(x = NULL, y = "Confirmed cases\nper week") + th
bx <- lil %>% filter(!is.na(iip), ano >= 2021) %>% mutate(ano = factor(ano))
f6c <- ggplot(bx, aes(ano, iip)) + geom_boxplot(width = 0.6, outlier.size = 0.4, linewidth = 0.3, fill = "#d6e6f9", colour = INK2) +
  geom_point(data = bx %>% filter(mun6 == MD6), colour = ORANGE, size = 1.3, position = position_jitter(width = 0.12, height = 0, seed = 1)) +
  geom_hline(yintercept = c(1, 4), linetype = "dashed", linewidth = 0.3, colour = INK2) +
  labs(x = "Year", y = "Building infestation index (%)") + th
salva(f6a / f6b / f6c + plot_layout(heights = c(1, 0.7, 1.1)) + plot_annotation(tag_levels = "a"), "Fig6", 150)
cat("Figuras salvas:", length(list.files(fig)), "\n")

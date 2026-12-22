# Estrutura das planilhas (sem imprimir nomes ou identificadores)
setwd(Sys.getenv("CHIKV_ROOT", getwd()))  # project root (see README)
library(readxl)
sh <- function(f) { cat("\n#####", f, "\n"); for (s in excel_sheets(f)) { d <- read_excel(f, sheet = s, n_max = 2000)
  cat("--- aba:", s, "| linhas lidas:", nrow(d), "\n"); print(sapply(d, function(v) class(v)[1])) } }
sh("dados_marechal_SINAN_2020-2025.xlsx")
sh("dados_CHIKV_GAL_2025_AL.xlsx")
sh("dados_CHIKV_GAL_2020-2024_AL.xlsx")
f <- "dados LIRAa-LIA AL 2020-2026.xlsx"; cat("\n#####", f, "\n")
for (s in excel_sheets(f)) { d <- read_excel(f, sheet = s, col_names = FALSE); cat("--- aba:", s, dim(d), "\n"); print(as.data.frame(head(d, 12))) }
f <- "Dados_externos/ERA5_Land_AL/AL_semanal_2015_2025.xlsx"; cat("\n#####", f, "\n")
for (s in excel_sheets(f)) { d <- read_excel(f, sheet = s, n_max = 5); cat("--- aba:", s, "\n"); print(as.data.frame(d)) }

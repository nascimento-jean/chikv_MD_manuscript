# Exploracao da estrutura das bases (nao imprime identificadores)
setwd(Sys.getenv("CHIKV_ROOT", getwd()))  # project root (see README)
x <- readRDS("Dados_externos/SINAN_DATASUS/chik_AL_2025.rds"); cat(class(x), dim(x), "\n"); print(names(x))
for (y in c(2015, 2016, 2021, 2025)) {
  d <- readRDS(sprintf("Dados_externos/SINAN_DATASUS/chik_AL_%d.rds", y)); cat("\n==", y, nrow(d), "\n")
  print(table(d$CLASSI_FIN, useNA = "a")); print(table(d$CRITERIO, useNA = "a"))
  cat("ID_MN_RESI exemplo:", head(unique(as.character(d$ID_MN_RESI)), 3), "\n")
  cat("MD resid:", sum(substr(as.character(d$ID_MN_RESI), 1, 6) == "270470", na.rm = TRUE), "\n")
  cat("classe DT_SIN_PRI:", class(d$DT_SIN_PRI), as.character(range(d$DT_SIN_PRI, na.rm = TRUE)), "\n")
}
d <- readRDS("Dados_externos/SINAN_DATASUS/deng_AL_2024.rds"); cat("\ndengue cols:", ncol(d), "\n"); print(table(d$CLASSI_FIN, useNA = "a"))
g <- readRDS("Dados_externos/GAL_2020_2024/gal_2020_2024_harmonizado.rds"); cat("\nGAL harmonizado", dim(g), "\n"); print(names(g))
m <- readRDS("Dados_externos/Malha_AL/municipios_AL.rds"); cat("\nmalha", class(m), "\n"); print(names(m))

# 00d - Exploracao dos extratos GAL/LACEN-AL de arboviroses 2025 (imprime so frequencias)
setwd(Sys.getenv("CHIKV_ROOT", getwd()))  # project root (see README)
suppressMessages({library(dplyr)})
dir <- "Dados_externos/LACEN_arbovirus_2025"
tri <- c("Jan-Mar_2025", "Abr-Jun_2025", "Jul-Set_2025", "Out-Dez_2025")
le <- function(t) {
  d <- read.csv2(file.path(dir, t, "data.csv"), fileEncoding = "latin1", colClasses = "character",
                 check.names = FALSE, quote = "", na.strings = c("", "NA"))
  nm <- names(d); ct <- which(nm == "Valor CT")
  nm[ct] <- paste0("CT_", c("Dengue", "Zika", "Chikungunya"))
  names(d) <- nm; d$trimestre <- t; d
}
d <- bind_rows(lapply(tri, le))
cat("Linhas:", nrow(d), " Colunas:", ncol(d), "\n"); print(table(d$trimestre))
f <- function(v) { cat("\n==", v, "\n"); print(sort(table(d[[v]], useNA = "ifany"), decreasing = TRUE)[1:min(25, length(unique(d[[v]])))]) }
for (v in c("Exame", "Metodologia", "Status Exame", "Agravo da Requisição", "Nome da Pesquisa", "Finalidade",
            "Descrição Finalidade", "Material Clínico", "Amostra", "Estado de Residência", "Laboratório de Execução",
            "Dengue", "Zika", "Chikungunya", "Sorotipo", "Kit", "Fabricante", "Reteste", "Exame Correlativo (S/N)",
            "Requisição Correlativo (S/N)", "Tipo Idade", "Sexo"))
  if (v %in% names(d)) f(v)
cat("\nRequisicoes unicas:", n_distinct(d$Requisição), " Codigos de amostra unicos:", n_distinct(d$`Código da Amostra`), "\n")
cat("Linhas duplicadas exatas:", sum(duplicated(d[, setdiff(names(d), "trimestre")])), "\n")
cat("Requisicao repetida:", sum(duplicated(d$Requisição)), "\n")
cat("Paciente (CNS) repetido entre nao-NA:", sum(duplicated(na.omit(d$`CNS do Paciente`))), "\n")
cat("\nDatas de coleta (faixa):\n"); dc <- as.Date(d$`Data da Coleta`, "%d-%m-%Y"); print(summary(dc)); print(head(d$`Data da Coleta`, 3))
cat("\nChik x Status:\n"); print(table(d$Chikungunya, d$`Status Exame`, useNA = "ifany"))
cat("\nCT Chik (amostra de valores):\n"); print(head(sort(unique(d$CT_Chikungunya)), 20))
cat("\nMunicipio MD (IBGE 270470) por resultado Chik:\n")
print(table(substr(d$`IBGE Município de Residência`, 1, 6) == "270470", d$Chikungunya, useNA = "ifany"))
saveRDS(d, file.path(tempdir(), "lacen2025_bruto.rds"))  # raw extract kept only in a temporary folder
cat("\nAno da coleta x trimestre:\n"); print(table(format(dc, "%Y"), d$trimestre, useNA = "ifany"))
cat("\nMes da coleta 2025:\n"); print(table(format(dc[format(dc, "%Y") == "2025"], "%m")))
dl <- as.Date(d$`Data da Liberação`, "%d-%m-%Y"); cat("\nAno-mes da liberacao x trimestre:\n"); print(table(format(dl, "%Y-%m"), d$trimestre, useNA = "ifany"))
cat("\nChik x Agravo da requisicao:\n"); print(table(d$`Agravo da Requisição`, d$Chikungunya, useNA = "ifany")[1:6, ])
cat("\nFormato de datas (exemplos):\n"); print(head(d$`Data do 1º Sintomas`, 3)); print(head(d$`Data de Nascimento`, 2) |> nchar())
cat("\nIdade/sexo faltantes:", sum(is.na(d$Idade)), sum(is.na(d$Sexo)), "\n")
cat("CT Chik vazio entre detectaveis:", sum(d$Chikungunya == "Detectável" & is.na(d$CT_Chikungunya), na.rm = TRUE), "\n")
cat("Codigo de amostra duplicado:", sum(duplicated(d$`Código da Amostra`)), "\n")

# 02a - Banco unico GAL/LACEN-AL 2025: RT-qPCR do painel de arbovirus (ZDC), resultado para CHIKV
# Entrada: Dados_externos/LACEN_arbovirus_2025/<trimestre>/data.csv (extraidos dos 4 zips trimestrais Jan-Mar, Abr-Jun, Jul-Set, Out-Dez_2025)
# NOTA (22/12/2026): a pedido do usuario, os zips e os CSVs extraidos foram excluidos apos a unificacao; a fonte passa a ser o xlsx de saida.
#   Este script fica como registro do procedimento (leitura sem aspas, latin1, datas dd-mm-aaaa, Ct de CHIKV na 3a coluna "Valor CT").
# Saida: dados_CHIKV_GAL_2025_AL_completo.xlsx (raiz do projeto), mesmas 18 colunas do extrato anterior
#        (sem nome, documento, endereco ou telefone) + Agravo da Requisicao e Data da Liberacao
setwd(Sys.getenv("CHIKV_ROOT", getwd()))  # project root (see README)
suppressMessages({library(dplyr); library(writexl); library(readxl)})
dir <- "Dados_externos/LACEN_arbovirus_2025"
tri <- c("Jan-Mar_2025", "Abr-Jun_2025", "Jul-Set_2025", "Out-Dez_2025")
le <- function(t) {
  d <- read.csv2(file.path(dir, t, "data.csv"), fileEncoding = "latin1", colClasses = "character",
                 check.names = FALSE, quote = "", na.strings = c("", "NA"))
  nm <- names(d); ct <- which(nm == "Valor CT"); nm[ct] <- paste0("CT_", c("Dengue", "Zika", "Chikungunya")); names(d) <- nm
  d$trimestre_arquivo <- t; d
}
d <- bind_rows(lapply(tri, le))
cat("Linhas lidas:", nrow(d), "\n")
dt <- function(x) as.Date(x, "%d-%m-%Y")
b <- d %>%
  filter(Chikungunya %in% c("Detectável", "Não Detectável")) %>%
  transmute(Requisição, `Municipio do Solicitante`, `IBGE Município Solicitante` = as.numeric(`IBGE Município Solicitante`),
            `Estado do Solicitante`, `Data do 1º Sintomas` = dt(`Data do 1º Sintomas`), Idade = as.numeric(Idade), `Tipo Idade`, Sexo,
            `Idade Gestacional`, `Raça/Cor`, `Municipio de Residência`, `IBGE Município de Residência` = as.numeric(`IBGE Município de Residência`),
            `Estado de Residência`, Zona, `Data da Coleta` = dt(`Data da Coleta`), `Status Exame`, Chikungunya,
            `Valor CT` = CT_Chikungunya, `Agravo da Requisição`, `Data da Liberação` = dt(`Data da Liberação`), trimestre_arquivo) %>%
  distinct()
cat("Registros com resultado para CHIKV:", nrow(b), "\n"); print(table(b$Chikungunya))
cat("Por UF de residencia:\n"); print(table(b$`Estado de Residência`, b$Chikungunya, useNA = "ifany"))
# conferencia com o extrato anterior (so detectaveis)
o <- read_excel("dados_CHIKV_GAL_2025_AL.xlsx")
num <- function(x) round(as.numeric(gsub(",", ".", x)), 2)
ko <- paste(o$Requisição, as.Date(o$`Data da Coleta`), num(o$`Valor CT`)); kn <- paste(b$Requisição, b$`Data da Coleta`, num(b$`Valor CT`))
cat("Detectaveis do extrato anterior encontrados no banco novo:", sum(ko %in% kn), "de", nrow(o), "\n")
cat("Kit (exames com resultado para CHIKV):\n"); print(table(d$Kit[d$Chikungunya %in% c("Detectável", "Não Detectável")], useNA = "ifany"))
write_xlsx(b, "dados_CHIKV_GAL_2025_AL_completo.xlsx")
cat("Gravado: dados_CHIKV_GAL_2025_AL_completo.xlsx\n")

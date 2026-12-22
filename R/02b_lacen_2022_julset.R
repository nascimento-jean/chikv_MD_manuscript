# 02b - Extrato GAL/LACEN-AL de jul-set 2022 (liberacao), que faltava no extrato 2020-2024
# Entrada: Dados_externos/LACEN_2022_JulSet/data.csv (do zip Julho-Setembro_2022.zip)
# NOTA (22/12/2026): a pedido do usuario, o zip e o CSV foram excluidos apos a harmonizacao; a fonte passa a ser o .rds de saida.
# Particularidades: exame "Chikungunya, Biologia Molecular" (RT-qPCR especifica para CHIKV, kit Biomol ZDC/IBMP),
#   com resultado na coluna "Resultado" e Ct nao registrado (coluna CT vazia em todos os registros)
# Saida: Dados_externos/GAL_2020_2024/gal_2022_JulSet_harmonizado.rds, mesmas colunas do extrato harmonizado 2020-2024
#   (sem nome, documento, endereco ou telefone)
setwd(Sys.getenv("CHIKV_ROOT", getwd()))  # project root (see README)
suppressMessages({library(dplyr)})
d <- read.csv2("Dados_externos/LACEN_2022_JulSet/data.csv", fileEncoding = "latin1", colClasses = "character",
               check.names = FALSE, quote = "", na.strings = c("", "NA"))
cat("Linhas:", nrow(d), "\n"); print(table(d$Exame)); print(table(d$Kit)); print(table(d$Resultado, useNA = "ifany"))
dt <- function(x) as.Date(x, "%d-%m-%Y")
h <- d %>% transmute(Requisição = as.numeric(Requisição), `Municipio do Solicitante`, `IBGE Município Solicitante` = as.numeric(`IBGE Município Solicitante`),
                     `Estado do Solicitante`, `Data do 1º Sintomas` = dt(`Data do 1º Sintomas`), Idade = as.numeric(Idade), `Tipo Idade`, Sexo,
                     `Idade Gestacional`, `Raça/Cor`, `Municipio de Residência`, `IBGE Município de Residência` = as.numeric(`IBGE Município de Residência`),
                     `Estado de Residência`, Zona, `Data da Coleta` = dt(`Data da Coleta`), `Status Exame`, Chikungunya = Resultado,
                     `Valor CT` = as.numeric(gsub(",", ".", CT)), arquivo = "Julho-Setembro_2022.zip (data.csv)", ano_arquivo = 2022L,
                     ano_coleta = as.integer(format(`Data da Coleta`, "%Y")))
g1 <- readRDS("Dados_externos/GAL_2020_2024/gal_2020_2024_harmonizado.rds")
cat("Colunas iguais ao extrato harmonizado:", identical(names(h), names(g1)), "\n")
cat("Classes iguais:", identical(sapply(h, function(x) class(x)[1]), sapply(g1, function(x) class(x)[1])), "\n")
saveRDS(h, "Dados_externos/GAL_2020_2024/gal_2022_JulSet_harmonizado.rds")
cat("Gravado:", nrow(h), "registros; coleta por mes:\n"); print(table(format(h$`Data da Coleta`, "%Y-%m")))

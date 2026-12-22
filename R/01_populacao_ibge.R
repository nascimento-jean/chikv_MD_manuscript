# Populacao residente dos 102 municipios de Alagoas, 2015-2025 (IBGE/SIDRA)
# 6579: estimativas anuais (1 de julho); 9514: Censo 2022; 2023 por interpolacao linear 2022-2024.
# JSON baixados de https://apisidra.ibge.gov.br/values/t/6579/n6/in%20n3%2027/v/all/p/all
# e https://apisidra.ibge.gov.br/values/t/9514/n6/in%20n3%2027/v/93/p/2022/c2/6794/c287/100362/c286/113635
setwd(Sys.getenv("CHIKV_ROOT", getwd()))  # project root (see README)
suppressMessages({library(jsonlite); library(dplyr)})
get_sidra <- function(f) { x <- fromJSON(f); names(x) <- x[1, ]; x[-1, ] }
e <- get_sidra("Manuscrito/Resultados/sidra/t6579.json")
e <- e %>% transmute(cod7 = `Município (Código)`, ano = as.integer(`Ano (Código)`), pop = as.numeric(Valor))
c22 <- get_sidra("Manuscrito/Resultados/sidra/t9514.json")
c22 <- c22 %>% transmute(cod7 = `Município (Código)`, ano = 2022L, pop = as.numeric(Valor))
pop <- bind_rows(e %>% filter(ano %in% 2015:2025, ano != 2022), c22) %>% distinct(cod7, ano, .keep_all = TRUE)
cat("anos disponiveis:", sort(unique(pop$ano)), "\n")
for (a in 2015:2025) if (!a %in% pop$ano) {
  p0 <- pop %>% filter(ano == a - 1); p1 <- pop %>% filter(ano == a + 1)
  pop <- bind_rows(pop, inner_join(p0, p1, by = "cod7") %>% transmute(cod7, ano = a, pop = (pop.x + pop.y) / 2))
  cat("interpolado:", a, "\n") }
pop <- pop %>% mutate(cod6 = substr(cod7, 1, 6)) %>% arrange(cod7, ano)
stopifnot(n_distinct(pop$cod7) == 102, all(table(pop$ano) == 102))
write.csv(pop, "Manuscrito/Resultados/populacao_AL_2015_2025.csv", row.names = FALSE)
print(pop %>% filter(cod6 == "270470"))
print(pop %>% group_by(ano) %>% summarise(AL = sum(pop)))

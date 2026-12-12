# Valores que o INE publica já calculados por município, para validar o pels
# de forma independente (tests/testthat/test-ine.R). Escreve
# tests/testthat/ref/ine.csv: id (do pels), dico, ano, valor, ind (do INE).
#
#   Rscript pipe/refs.R
#
# O pels calcula estes indicadores a partir das contagens (população por idade,
# nados-vivos); o INE publica-os prontos. Coincidirem, a menos do arredondamento
# do INE, confirma de uma vez a obtenção, a correspondência dos municípios e a
# aritmética, sem depender da aplicação de mortalidade.

source(file.path("pipe", "ine.R"))

REFS <- list(
  ind_env = "0012909",      # Índice de envelhecimento (NUTS 2024)
  ind_dep_ido = "0012910",  # Índice de dependência de idosos
  ind_dep_jov = "0012906",  # Índice de dependência de jovens
  tbn = "0013044",          # Taxa bruta de natalidade
  tbm = "0013046",          # Taxa bruta de mortalidade
  residuos = "0012765",     # Resíduos urbanos recolhidos por habitante
  isf = "0008274"           # Índice sintético de fecundidade (NUTS 2013)
)
# Anos a comparar, dentro dos que cada indicador publica.
ANOS_REF <- c(2011L, 2016L, 2021L, 2024L)

mun <- utils::read.csv(file.path("inst", "geo", "mun.csv"), encoding = "UTF-8", colClasses = "character")
out <- list()
for (id in names(REFS)) {
  ind <- REFS[[id]]
  anos <- intersect(ANOS_REF, ine_anos(ind))
  m <- ine_meta(ind)
  for (a in anos) {
    args <- list(ind, dim1 = codigo_ano(ind, a))
    for (d in setdiff(unique(m$dim_num), 1:2)) args[[paste0("dim", d)]] <- codigo_total(ind, d)
    r <- do.call(ine_dados, args)
    geo <- geo_ine(r$geocod, mun$dico)
    ok <- !is.na(geo) & !geo %in% c("pt", "pt1") & is.finite(r$valor)
    if (sum(ok) < 300) {
      message(id, " ", ind, " ", a, ": só ", sum(ok), " municípios; fica de fora")
      next
    }
    out[[length(out) + 1]] <- data.frame(id = id, dico = geo[ok], ano = a, valor = r$valor[ok], ind = ind)
    message(id, " ", ind, " ", a, ": ", sum(ok), " municípios")
  }
}
ref <- do.call(rbind, out)
utils::write.csv(ref, file.path("tests", "testthat", "ref", "ine.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("ref/ine.csv: ", nrow(ref), " valores")

# Valores de referência da app actual para os testes de regressão.
#
#   Rscript pipe/oraculo.R [pasta-da-app-actual]
#
# Escreve tests/testthat/ref/cap_a.csv: os indicadores do capítulo "Quem somos?"
# calculados pela app actual (planning_indicator_table) para um conjunto de
# unidades que cobre todos os casos (ULS inteira, ULS partilhada nos dois modos,
# grupo de ULS, município ambíguo, NUTS 2013 e 2024, região de saúde, país).
# Corre-se uma vez; depois os testes não precisam da app actual.

args <- commandArgs(trailingOnly = TRUE)
antiga <- normalizePath(if (length(args) > 0) args[[1]] else "../scripts/mortality-app-smr", mustWork = TRUE)
raiz <- normalizePath(".", mustWork = TRUE)
suppressMessages({ library(tibble); library(dplyr); library(tidyr); library(purrr); library(glue) })

env <- new.env(parent = globalenv())
assign("app_dir", antiga, envir = env)
owd <- setwd(antiga)
for (f in c("config", "helpers", "regions", "metrics", "standardisation", "avoidable", "infant", "regional_rows",
            "planning_parish", "planning_indicators", "life_expectancy", "planning_under75", "planning_standardised")) sys.source(file.path("R", paste0(f, ".R")), envir = env)

ids <- c(pop_total = "pop", pct_0_14 = "pct_0_14", pct_65_plus = "pct_65_mais", pct_75_plus = "pct_75_mais",
         ageing_index = "ind_env", youth_dependency = "ind_dep_jov", old_dependency = "ind_dep_ido",
         births = "nados", birth_rate = "tbn", fertility_index = "isf",
         census_population = "pop_censo", census_population_change = "var_censo")
casos <- list(
  list(v = "2024", areas = c("ULS Braga", "ULS São José", "ULS Santa Maria", "ULS Lisboa Ocidental", "ULS Santo António",
                             "ULS Vila Nova de Gaia/Espinho", "ULS Santo António + São João", "Lisboa", "Lagoa (R.A.A.)",
                             "Lagoa", "Norte", "Grande Lisboa", "ARS Norte", "Continente", "Portugal")),
  list(v = "2013", areas = c("Norte", "Área Metropolitana de Lisboa", "Alentejo"))
)
anos <- 1992:2025
ref <- map_dfr(casos, function(k) {
  lookup <- env$get_nuts_lookup(k$v)
  map_dfr(c("whole", "parish"), function(modo) {
    x <- env$planning_indicator_table(k$areas, anos, ids = names(ids), lookup = lookup, mode = modo, basis = "mean")
    tibble(area = x$area, versao = k$v, modo = ifelse(modo == "whole", "inteiro", "freguesias"),
           id = unname(ids[x$indicator]), ano = x$year, valor = x$value, li = x$lower, ls = x$upper)
  })
})
setwd(owd)
ref <- ref[is.finite(ref$valor), ]
utils::write.csv(ref, file.path(raiz, "tests", "testthat", "ref", "cap_a.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message(nrow(ref), " valores de referência")

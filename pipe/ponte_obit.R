# Ponte, parte 2: óbitos por idade (todas as causas) para a esperança de vida.
#
#   Rscript pipe/ponte_obit.R [pasta-da-app-actual]
#
# Escreve em inst/dados/:
#   obit.parquet      ano, geo, sexo, idade, obitos: óbitos por grupo quinquenal,
#                     já completados (os óbitos sem idade publicada de cada
#                     município espalhados pelas idades, como na app actual)
#   obit_esp.parquet  ano, geo, sexo, esp: quantos desses foram espalhados
#   obit_inf.parquet  ano, geo, sexo, inf: óbitos com menos de 1 ano
#
# geo é o DICO de um município, ou o id de uma unidade quando o INE publica a
# linha dessa unidade (Portugal, Continente, NUTS e as ULS que coincidem com uma
# NUTS III): essa linha substitui a soma dos municípios e não tem óbitos
# espalhados. Nos anos reconstruídos a partir dos óbitos semanais (2025) só há
# linhas de unidades, nenhuma municipal.

args <- commandArgs(trailingOnly = TRUE)
antiga <- normalizePath(if (length(args) > 0) args[[1]] else "../scripts/mortality-app-smr", mustWork = TRUE)
raiz <- normalizePath(".", mustWork = TRUE)
stopifnot(file.exists(file.path(raiz, "DESCRIPTION")))
suppressMessages({ library(tibble); library(dplyr); library(tidyr); library(purrr); library(glue) })

env <- new.env(parent = globalenv())
assign("app_dir", antiga, envir = env)
owd <- setwd(antiga)
for (f in c("config", "helpers", "regions", "metrics", "standardisation", "avoidable", "infant", "regional_rows",
            "planning_parish", "planning_indicators", "life_expectancy", "planning_under75", "planning_standardised")) {
  sys.source(file.path("R", paste0(f, ".R")), envir = env)
}

mun <- utils::read.csv(file.path(raiz, "inst", "geo", "mun.csv"), encoding = "UTF-8", colClasses = "character")
uni <- utils::read.csv(file.path(raiz, "inst", "geo", "uni.csv"), encoding = "UTF-8", colClasses = "character")
dico_de <- setNames(mun$dico, mun$nome)
geo_de <- function(area) {
  out <- unname(dico_de[area])
  out[area == "Portugal"] <- "pt"
  out[area == "Continente"] <- "pt1"
  out
}
idade_inf <- function(x) as.integer(sub("^([0-9]+).*$", "\\1", x))

l24 <- env$get_nuts_lookup("2024")
l13 <- env$get_nuts_lookup("2013")
municipios <- sort(unique(as.character(l24$municipality)))
regionais <- uni[!uni$tipo %in% c("mun"), ]

anos <- sort(union(env$life_death_years(), env$planning_calendar_years()))
message("anos: ", paste(range(anos), collapse = "-"), " (", length(anos), ")")

obit <- esp <- inf <- list()
for (ano in anos) {
  bloco <- env$life_year_block(ano, municipios)
  if (is.null(bloco)) next
  for (sexo in c("HM", "H", "M")) {
    b <- bloco[[sexo]]
    # Municípios (e as linhas próprias de Portugal e do Continente).
    proprios <- names(b$has_row)[b$has_row]
    linhas <- intersect(rownames(b$deaths), c(municipios, proprios))
    linhas <- linhas[!is.na(geo_de(linhas))]
    if (!isTRUE(b$calendar)) {
      linhas_mun <- intersect(linhas, municipios)
    } else {
      linhas_mun <- character(0)
    }
    linhas_pub <- intersect(linhas, c("Portugal", "Continente"))
    for (l in c(linhas_mun, linhas_pub)) {
      v <- b$deaths[l, ]
      if (all(is.na(v))) next
      obit[[length(obit) + 1]] <- tibble(ano = ano, geo = geo_de(l), sexo = sexo, idade = idade_inf(colnames(b$deaths)), obitos = unname(v))
    }
    esp[[length(esp) + 1]] <- tibble(ano = ano, geo = geo_de(c(linhas_mun, linhas_pub)), sexo = sexo,
                                     esp = unname(b$spread[c(linhas_mun, linhas_pub)]))
    inf_l <- intersect(names(b$infant), c(municipios, "Portugal", "Continente"))
    inf[[length(inf) + 1]] <- tibble(ano = ano, geo = geo_de(inf_l), sexo = sexo, inf = unname(b$infant[inf_l]))
    # Linhas publicadas de unidades (NUTS, ULS iguais a uma NUTS III, regiões).
    for (i in seq_len(nrow(regionais))) {
      r <- regionais[i, ]
      if (r$id %in% c("pt", "pt1")) next
      versao <- if (grepl("_13$", r$tipo)) "2013" else "2024"
      lk <- if (versao == "2013") l13 else l24
      v <- tryCatch(env$planning_regional_area_deaths(r$nome, ano, sexo, b, versao, lk, measure = "all"),
                    error = function(e) NULL)
      if (is.null(v) || all(is.na(v))) next
      obit[[length(obit) + 1]] <- tibble(ano = ano, geo = r$id, sexo = sexo, idade = idade_inf(names(v) %||% colnames(b$deaths)), obitos = unname(v))
    }
  }
  message(ano, " ", appendLF = FALSE)
}
message("")
setwd(owd)

obit <- bind_rows(obit)
stopifnot(!anyNA(obit$geo), !anyNA(obit$idade), !anyDuplicated(obit[c("ano", "geo", "sexo", "idade")]))
esp <- bind_rows(esp) |> filter(!is.na(geo))
inf <- bind_rows(inf) |> filter(!is.na(geo))
escrever <- function(x, nome) nanoparquet::write_parquet(as.data.frame(x), file.path(raiz, "inst", "dados", nome))
escrever(obit, "obit.parquet")
escrever(esp, "obit_esp.parquet")
escrever(inf, "obit_inf.parquet")
message(glue("obit {nrow(obit)} (unidades com linha própria: {length(unique(obit$geo[!obit$geo %in% mun$dico]))}), ",
             "esp {nrow(esp)}, inf {nrow(inf)}"))

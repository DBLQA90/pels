# Ponte: lê os dados da app actual (mortality-app-smr) e escreve o armazém do pels.
#
#   Rscript pipe/ponte.R [pasta-da-app-actual]
#
# Provisória: serve enquanto os scripts de obtenção (tools/fetch_*) não passam
# para pipe/. Escreve:
#   inst/geo/mun.csv    municípios (DICO) e as suas regiões
#   inst/geo/uni.csv    todas as unidades (id curto, tipo, nome)
#   inst/geo/pert.csv   pertença inteira de cada unidade aos municípios
#   inst/dados/pesos.parquet ponderação por freguesias das ULS partilhadas
#   inst/dados/pop.parquet   população residente (estimativas), sexo x idade
#   inst/dados/nasc.parquet  nados-vivos por idade da mãe
#   inst/dados/censo.parquet população dos Censos, sexo x idade
#
# Os municípios são identificados pelo DICO (4 caracteres), estável entre as
# versões NUTS 2013 e 2024; o código de 7 caracteres do INE muda com a versão.
# Linhas publicadas pelo INE para Portugal e o Continente ficam com geo "pt" e
# "pt1": incluem acontecimentos de residência desconhecida.

args <- commandArgs(trailingOnly = TRUE)
antiga <- if (length(args) > 0) args[[1]] else Sys.getenv("PELS_APP_ANTIGA", "../scripts/mortality-app-smr")
antiga <- normalizePath(antiga, mustWork = TRUE)
raiz <- normalizePath(".", mustWork = TRUE)
stopifnot(file.exists(file.path(raiz, "DESCRIPTION")))

suppressMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(glue)
})

ler <- function(...) readRDS(file.path(antiga, ...))
escrever_csv <- function(x, ...) utils::write.csv(x, file.path(raiz, ...), row.names = FALSE, fileEncoding = "UTF-8", na = "")
escrever_pq <- function(x, nome) nanoparquet::write_parquet(as.data.frame(x), file.path(raiz, "inst", "dados", nome))

# ---------------------------------------------------------------- geografia
l24 <- ler("data", "nuts_lookup_2024.rds")
l13 <- ler("data", "nuts_lookup_2013.rds")
cod <- function(x, a, b) substr(x, a, b)
mun <- tibble(
  dico = cod(l24$municipality_code, 4, 7),
  nome = l24$municipality,
  n1 = ifelse(l24$nuts1 == "Continente", "pt1", ifelse(grepl("Açores", l24$nuts2), "pt2", "pt3")),
  n2_24 = cod(l24$municipality_code, 1, 2), n3_24 = cod(l24$municipality_code, 1, 3),
  n2_24_nome = l24$nuts2, n3_24_nome = l24$nuts3
)
i13 <- match(mun$dico, cod(l13$municipality_code, 4, 7))
stopifnot(!anyNA(i13), all(l13$municipality[i13] == mun$nome))
mun$n2_13 <- cod(l13$municipality_code[i13], 1, 2)
mun$n3_13 <- cod(l13$municipality_code[i13], 1, 3)
mun$n2_13_nome <- l13$nuts2[i13]
mun$n3_13_nome <- l13$nuts3[i13]
# Região-plano (CCDR): NUTS II 2024, com LVT = Grande Lisboa + Península de
# Setúbal + Oeste e Vale do Tejo. As regiões autónomas não têm região-plano.
mun$rp <- dplyr::case_when(
  mun$n2_24_nome == "Norte" ~ "rp1", mun$n2_24_nome == "Centro" ~ "rp2",
  mun$n2_24_nome %in% c("Grande Lisboa", "Península de Setúbal", "Oeste e Vale do Tejo") ~ "rp3",
  mun$n2_24_nome == "Alentejo" ~ "rp4", mun$n2_24_nome == "Algarve" ~ "rp5", TRUE ~ NA_character_
)
uls <- ler("data", "uls_lookup.rds")
ars_nomes <- c("ARS Norte", "ARS Centro", "ARS Lisboa e Vale do Tejo", "ARS Alentejo", "ARS Algarve")
ars <- uls[uls$kind == "ARS", ]
mun$ars <- paste0("ars", match(ars$unit, ars_nomes))[match(mun$nome, ars$municipality)]
mun$ars[!mun$nome %in% ars$municipality] <- NA_character_
escrever_csv(mun, "inst", "geo", "mun.csv")

# Unidades. Os ids são curtos e permanentes: uma unidade nova recebe um id novo.
uls_inteiras <- sort(unique(uls$unit[uls$kind == "ULS"]))
uls_part <- sort(unique(uls$unit[uls$kind == "ULS (partilhada)"]))
uls_grupo <- sort(unique(uls$unit[uls$kind == "ULS (grupo)"]))
uls_todas <- sort(c(uls_inteiras, uls_part))
id_uls <- setNames(sprintf("u%02d", seq_along(uls_todas)), uls_todas)
id_grupo <- setNames(paste0("ug", seq_along(uls_grupo)), uls_grupo)
rp_nomes <- c(rp1 = "Norte", rp2 = "Centro", rp3 = "Lisboa e Vale do Tejo", rp4 = "Alentejo", rp5 = "Algarve")

uni <- bind_rows(
  tibble(id = paste0("m", mun$dico), tipo = "mun", nome = mun$nome),
  tibble(id = unname(id_uls), tipo = ifelse(names(id_uls) %in% uls_part, "ulsp", "uls"), nome = names(id_uls)),
  tibble(id = unname(id_grupo), tipo = "ulsg", nome = names(id_grupo)),
  distinct(tibble(id = paste0("n3_13_", mun$n3_13), tipo = "n3_13", nome = mun$n3_13_nome)),
  distinct(tibble(id = paste0("n2_13_", mun$n2_13), tipo = "n2_13", nome = mun$n2_13_nome)),
  distinct(tibble(id = paste0("n3_24_", mun$n3_24), tipo = "n3_24", nome = mun$n3_24_nome)),
  distinct(tibble(id = paste0("n2_24_", mun$n2_24), tipo = "n2_24", nome = mun$n2_24_nome)),
  tibble(id = names(rp_nomes), tipo = "rp", nome = unname(rp_nomes)),
  tibble(id = paste0("ars", 1:5), tipo = "ars", nome = ars_nomes),
  tibble(id = c("pt1", "pt"), tipo = c("cont", "pais"), nome = c("Continente", "Portugal"))
)
stopifnot(!anyDuplicated(uni$id))
escrever_csv(uni, "inst", "geo", "uni.csv")

# Pertença inteira (modo "município inteiro"). Uma parte de município marcada
# whole = FALSE em uls_parish (Lomba, em Gondomar) não leva o município inteiro.
dico_de <- setNames(mun$dico, mun$nome)
par <- ler("data", "uls_parish.rds")
uls_rows <- uls[uls$kind %in% c("ULS", "ULS (partilhada)", "ULS (grupo)"), ]
uls_rows$uni <- c(id_uls, id_grupo)[uls_rows$unit]
pert <- bind_rows(
  tibble(uni = paste0("m", mun$dico), dico = mun$dico),
  tibble(uni = uls_rows$uni, dico = dico_de[uls_rows$municipality]),
  tibble(uni = paste0("n3_13_", mun$n3_13), dico = mun$dico),
  tibble(uni = paste0("n2_13_", mun$n2_13), dico = mun$dico),
  tibble(uni = paste0("n3_24_", mun$n3_24), dico = mun$dico),
  tibble(uni = paste0("n2_24_", mun$n2_24), dico = mun$dico),
  tibble(uni = mun$rp, dico = mun$dico) |> filter(!is.na(uni)),
  tibble(uni = mun$ars, dico = mun$dico) |> filter(!is.na(uni)),
  tibble(uni = "pt1", dico = mun$dico[mun$n1 == "pt1"]),
  tibble(uni = "pt", dico = mun$dico)
) |> distinct()
stopifnot(!anyNA(pert$dico), all(pert$uni %in% uni$id))
escrever_csv(pert, "inst", "geo", "pert.csv")

# ---------------------------------------------------- ponderação por freguesias
# Reaproveita as funções da app actual: partes do censo de 2021 por base
# (total, grupo etário, mulheres 15-49...) e, desde 2014, as partes reais de
# cada ano nos nados-vivos e nos óbitos.
env <- new.env(parent = globalenv())
assign("app_dir", antiga, envir = env)
owd <- setwd(antiga)
# A mesma ordem de carregamento dos testes da app actual (run_tests.R).
ficheiros <- c("config", "helpers", "regions", "metrics", "standardisation", "avoidable", "infant", "regional_rows",
               "planning_parish", "planning_indicators", "life_expectancy", "planning_under75", "planning_standardised")
for (f in file.path("R", paste0(ficheiros, ".R"))) {
  sys.source(f, envir = env)
}
quotas <- env$planning_parish_shares()
reais <- bind_rows(
  mutate(env$planning_parish_actual("births"), base = "nasc"),
  mutate(env$planning_parish_actual("deaths"), base = "obit")
)
setwd(owd)
pesos <- bind_rows(
  tibble(uni = id_uls[quotas$unit], dico = dico_de[quotas$municipality], base = quotas$basis, ano = NA_integer_, peso = quotas$weight),
  tibble(uni = id_uls[reais$unit], dico = dico_de[reais$municipality], base = reais$base, ano = as.integer(reais$year), peso = reais$weight)
)
stopifnot(!anyNA(pesos$uni), !anyNA(pesos$dico))
escrever_pq(pesos, "pesos.parquet")

# ---------------------------------------------------------------- dados
geo_de <- function(area) {
  out <- unname(dico_de[area])
  out[area == "Portugal"] <- "pt"
  out[area == "Continente"] <- "pt1"
  out
}
idade_inf <- function(x) as.integer(sub("^([0-9]+).*$", "\\1", x))
anos_de <- function(pasta) sort(as.integer(sub("^year_([0-9]{4})\\.rds$", "\\1", list.files(pasta, "^year_[0-9]{4}\\.rds$"))))

snap <- file.path(antiga, "data", "snapshots")
pop <- map_dfr(anos_de(file.path(snap, "population")), function(a) {
  x <- readRDS(file.path(snap, "population", sprintf("year_%d.rds", a)))
  x <- x[x$sex %in% c("H", "M"), ]
  tibble(ano = as.integer(x$year), geo = geo_de(x$area), sexo = x$sex, idade = idade_inf(x$age_band), pop = x$pop)
}) |> filter(!is.na(geo))
stopifnot(!anyNA(pop$idade))
escrever_pq(pop, "pop.parquet")

# Nados-vivos: o total (0012434) e a distribuição pela idade da mãe (0012441) em
# grupos quinquenais; "idade" e "idade_sup" são os limites (NA, NA = total;
# idade_sup NA = grupo aberto).
nasc_tot <- map_dfr(anos_de(file.path(snap, "births")), function(a) {
  x <- readRDS(file.path(snap, "births", sprintf("year_%d.rds", a)))
  tibble(ano = as.integer(x$year), geo = geo_de(x$area), idade = NA_integer_, idade_sup = NA_integer_, nados = x$births)
})
pasta_ma <- file.path(snap, "planning_extra", "births_by_mother_age")
nasc_idade <- map_dfr(anos_de(pasta_ma), function(a) {
  x <- readRDS(file.path(pasta_ma, sprintf("year_%d.rds", a)))
  x <- x[grepl("^[0-9]+ - [0-9]+ anos$|^[0-9]+ e mais anos$|^Menos de", x$category), ]
  tibble(ano = as.integer(x$year), geo = geo_de(x$area), cat = x$category, nados = x$value)
})
message("categorias de idade da mãe: ", paste(sort(unique(nasc_idade$cat)), collapse = "; "))
# Só grupos de cinco anos e o grupo aberto final; o INE junta por vezes um
# "15 - 49 anos", que se sobreporia aos quinquenais.
nasc_idade <- nasc_idade |>
  mutate(
    idade = idade_inf(cat),
    idade_sup = ifelse(grepl(" e mais ", cat), NA_integer_, suppressWarnings(as.integer(sub("^[0-9]+ - ([0-9]+) anos$", "\\1", cat))))
  ) |>
  filter(is.na(idade_sup) | idade_sup - idade == 4L) |>
  # Do grupo aberto mais baixo ("50 e mais") para cima só fica esse grupo: os
  # "50 - 54" e "55 e mais" que o acompanham já estão nele.
  group_by(ano) |>
  mutate(aberto = suppressWarnings(min(idade[is.na(idade_sup)]))) |>
  ungroup() |>
  filter(idade < aberto | (idade == aberto & is.na(idade_sup))) |>
  select(ano, geo, idade, idade_sup, nados)
nasc <- bind_rows(nasc_tot, nasc_idade) |> filter(!is.na(geo))
escrever_pq(nasc, "nasc.parquet")

pasta_c <- file.path(snap, "planning_extra", "census_population_by_age")
censo <- map_dfr(anos_de(pasta_c), function(a) {
  x <- readRDS(file.path(pasta_c, sprintf("year_%d.rds", a)))
  x <- x[grepl("^[0-9]", x$category), ]
  tibble(ano = as.integer(x$year), geo = geo_de(x$area), idade = idade_inf(x$category), pop = x$value)
})
pasta_t <- file.path(snap, "planning_extra", "census_population")
censo_t <- map_dfr(anos_de(pasta_t), function(a) {
  x <- readRDS(file.path(pasta_t, sprintf("year_%d.rds", a)))
  tibble(ano = as.integer(x$year), geo = geo_de(x$area), idade = NA_integer_, pop = x$value)
})
censo <- bind_rows(censo_t, censo) |> filter(!is.na(geo))
escrever_pq(censo, "censo.parquet")

message(glue("mun {nrow(mun)}, uni {nrow(uni)}, pert {nrow(pert)}, pesos {nrow(pesos)}, ",
             "pop {nrow(pop)}, nasc {nrow(nasc)}, censo {nrow(censo)}"))

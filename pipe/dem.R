# População, nados-vivos e Censos, do INE. Escreve em inst/dados/:
#   pop.parquet    ano, geo, sexo (H/M), idade, pop: estimativas a 31/12, grupos
#                  quinquenais (85 = 85 e mais)
#   nasc.parquet   ano, geo, idade, idade_sup, nados: o total (idade NA) e a
#                  distribuição pela idade da mãe (idade_sup NA = grupo aberto)
#   censo.parquet  ano, geo, idade, pop: população dos Censos, total (idade NA)
#                  e por grupo etário
#   pop_r2020.parquet  ano (2020), geo, sexo, idade, pop: o 31/12/2020 na base
#                  da série revista, para a população média de 2021 (ver
#                  construir_pop_r2020)
#
# geo é o DICO de um município, "pt" (Portugal) ou "pt1" (Continente): as linhas
# do país e do Continente são as publicadas, com os acontecimentos de residência
# desconhecida.

source(file.path("pipe", "ine.R"))

# Séries de população. Cada edição serve os anos indicados: 0012918 é uma
# estimativa revista (+1,7% em 2021, +5,3% em 2023 sobre 0008273), por isso
# serve todos os anos que publica; 0003182 (NUTS 2002) serve até 2013, onde a
# 0008273 tem outra distribuição por idades; a 0008273 serve 2014-2020.
POP_EDICOES <- list("0003182" = 1991:2013, "0008273" = 2014:2020, "0012918" = 2021:2100)

NASC_EDICOES <- list("0000003" = 1995:2013, "0008084" = 2014:2020, "0012434" = 2021:2100)
NASC_IDADE_EDICOES <- c("0005952", "0008092", "0012441")
CENSO_TOTAL <- "0014353"
CENSO_IDADE <- "0014164"
POP_MEDIA_REV <- "0012915"  # população média anual, NUTS 2024, desde 2021

dicos_mun <- function(raiz = ".") {
  utils::read.csv(file.path(raiz, "inst", "geo", "mun.csv"), encoding = "UTF-8", colClasses = "character")$dico
}

# Os anos de cada edição que ela publica, intersectados com os que serve.
anos_servidos <- function(edicoes) {
  out <- lapply(names(edicoes), function(i) {
    a <- intersect(edicoes[[i]], ine_anos(i))
    if (length(a)) data.frame(ano = a, ind = i) else NULL
  })
  do.call(rbind, out)
}

# Uma medida com uma dimensão própria (alvo: expressão regular sobre os rótulos)
# e todas as outras fixadas no total. Devolve geocod, categoria e valor; sem
# alvo, a categoria é "Total".
medida_ano <- function(ind, ano, alvo = NULL, renovar = FALSE) {
  m <- ine_meta(ind)
  pins <- list(dim1 = codigo_ano(ind, ano))
  alvo_dim <- NA_integer_
  for (d in setdiff(sort(unique(m$dim_num)), 1:2)) {
    rot <- m$categ_dsg[m$dim_num == d]
    e_alvo <- !is.null(alvo) && any(grepl(alvo, rot, ignore.case = TRUE)) &&
      all(grepl(alvo, rot, ignore.case = TRUE) | rot %in% ROTULOS_TOTAL)
    if (e_alvo) {
      alvo_dim <- d
      next
    }
    pins[[paste0("dim", d)]] <- codigo_total(ind, d)
  }
  if (!is.null(alvo) && is.na(alvo_dim)) stop(ind, ": não encontro a dimensão ", alvo, call. = FALSE)
  r <- do.call(ine_dados, c(list(ind), pins, list(renovar = renovar)))
  cat_col <- if (is.na(alvo_dim)) NULL else paste0("dim_", alvo_dim, "_t")
  data.frame(geocod = r$geocod, categoria = if (is.null(cat_col)) "Total" else r[[cat_col]], valor = r$valor)
}

construir_pop <- function(raiz = ".", renovar_desde = Inf) {
  dicos <- dicos_mun(raiz)
  plano <- anos_servidos(POP_EDICOES)
  out <- lapply(seq_len(nrow(plano)), function(i) {
    a <- plano$ano[i]; ind <- plano$ind[i]
    r <- ine_dados(ind, dim1 = codigo_ano(ind, a), renovar = a >= renovar_desde)
    r$geo <- geo_ine(r$geocod, dicos)
    r <- r[!is.na(r$geo) & r$dim_3_t %in% c("H", "M") & r$dim_4_t != "Total", ]
    x <- data.frame(ano = as.integer(a), geo = r$geo, sexo = r$dim_3_t, idade = idade_inf(r$dim_4_t), pop = r$valor)
    verificar_pais(x, a, "pop", 9.5e6, 12e6)
    stopifnot(length(unique(x$geo[x$geo %in% dicos])) == length(dicos), !anyNA(x$idade))
    x
  })
  pop <- do.call(rbind, out)
  stopifnot(!anyDuplicated(pop[c("ano", "geo", "sexo", "idade")]))
  escrever_pq(pop, "pop", raiz)
  invisible(pop)
}

# O total do país tem de ser plausível: um erro de fixação das dimensões soma
# categorias e dá um número que ainda parece uma população.
verificar_pais <- function(x, ano, coluna, lo, hi) {
  v <- sum(x[[coluna]][x$geo == "pt"], na.rm = TRUE)
  if (!is.finite(v) || v < lo || v > hi) stop(coluna, " ", ano, ": total do país implausível (", v, ")", call. = FALSE)
}

construir_nasc <- function(raiz = ".", renovar_desde = Inf) {
  dicos <- dicos_mun(raiz)
  plano <- anos_servidos(NASC_EDICOES)
  tot <- lapply(seq_len(nrow(plano)), function(i) {
    a <- plano$ano[i]
    r <- medida_ano(plano$ind[i], a, renovar = a >= renovar_desde)
    r$geo <- geo_ine(r$geocod, dicos)
    r <- r[!is.na(r$geo), ]
    x <- stats::aggregate(list(nados = r$valor), list(geo = r$geo), sum)
    x <- data.frame(ano = as.integer(a), geo = x$geo, idade = NA_integer_, idade_sup = NA_integer_, nados = x$nados)
    verificar_pais(x, a, "nados", 5e4, 2e5)
    stopifnot(sum(x$geo %in% dicos) == length(dicos))
    x
  })
  # Pela idade da mãe: só os grupos de cinco anos e o grupo aberto final. O INE
  # junta por vezes um "15 - 49 anos", que se sobreporia aos quinquenais, e tem
  # "50 - 54", "50 e mais" e "55 e mais" lado a lado: do grupo aberto mais baixo
  # para cima só fica esse.
  plano_i <- plano_edicoes(NASC_IDADE_EDICOES)
  por_idade <- lapply(seq_len(nrow(plano_i)), function(i) {
    a <- plano_i$ano[i]
    r <- medida_ano(plano_i$ind[i], a, alvo = "anos$|ignorad", renovar = a >= renovar_desde)
    r$geo <- geo_ine(r$geocod, dicos)
    r <- r[!is.na(r$geo) & grepl("^[0-9]+ - [0-9]+ anos$|^[0-9]+ e mais anos$|^Menos de", r$categoria), ]
    idade <- idade_inf(r$categoria)
    sup <- ifelse(grepl(" e mais ", r$categoria), NA_integer_,
                  suppressWarnings(as.integer(sub("^[0-9]+ - ([0-9]+) anos$", "\\1", r$categoria))))
    sup[grepl("^Menos de", r$categoria)] <- idade_inf(sub("^Menos de ", "", r$categoria[grepl("^Menos de", r$categoria)])) - 1L
    x <- data.frame(ano = as.integer(a), geo = r$geo, idade = idade, idade_sup = sup, nados = r$valor)
    x <- x[is.na(x$idade_sup) | x$idade_sup - x$idade == 4L, ]
    aberto <- suppressWarnings(min(x$idade[is.na(x$idade_sup)]))
    x <- x[x$idade < aberto | (x$idade == aberto & is.na(x$idade_sup)), ]
    # O aggregate deixa cair grupos com NA: o grupo aberto passa por -1.
    x$idade_sup[is.na(x$idade_sup)] <- -1L
    y <- stats::aggregate(list(nados = x$nados), x[c("ano", "geo", "idade", "idade_sup")], sum)
    y$idade_sup[y$idade_sup == -1L] <- NA_integer_
    y
  })
  por_idade <- do.call(rbind, por_idade)
  por_idade$idade_sup <- as.integer(por_idade$idade_sup)
  nasc <- rbind(do.call(rbind, tot), por_idade[c("ano", "geo", "idade", "idade_sup", "nados")])
  escrever_pq(nasc, "nasc", raiz)
  invisible(nasc)
}

construir_censo <- function(raiz = ".") {
  dicos <- dicos_mun(raiz)
  um <- function(ind, alvo) {
    lapply(ine_anos(ind)[ine_anos(ind) >= 1991], function(a) {
      r <- medida_ano(ind, a, alvo = alvo)
      r$geo <- geo_ine(r$geocod, dicos)
      r <- r[!is.na(r$geo), ]
      if (!is.null(alvo)) r <- r[grepl("^[0-9]", r$categoria), ]
      data.frame(ano = as.integer(a), geo = r$geo,
                 idade = if (is.null(alvo)) NA_integer_ else idade_inf(r$categoria), pop = r$valor)
    })
  }
  censo <- do.call(rbind, c(um(CENSO_TOTAL, NULL), um(CENSO_IDADE, "anos$|^Ignorado$")))
  censo$idade[is.na(censo$idade)] <- -1L
  censo <- stats::aggregate(list(pop = censo$pop), censo[c("ano", "geo", "idade")], sum)
  censo$idade <- as.integer(censo$idade)
  censo$idade[censo$idade == -1L] <- NA_integer_
  escrever_pq(censo[c("ano", "geo", "idade", "pop")], "censo", raiz)
  invisible(censo)
}

# O 31/12/2020 na base da série revista. A série 0012918 começa em 2021, mas o
# INE calcula as taxas de 2021 com a população média do ano (0012915), que é a
# média do 31/12/2020 revisto e do 31/12/2021 (a identidade verifica-se ao
# habitante em 2022, nos 308 municípios). Logo, em cada grupo etário que a
# 0012915 publica (0-14, 15-24, 25-64, 65-74, 75 e mais), por sexo:
#   2020 revisto = 2 x população média de 2021 - população a 31/12/2021;
# e, dentro do grupo, os grupos quinquenais ficam com a estrutura da série
# anterior (0008273) em 2020. Os totais reproduzem o INE; a distribuição fina
# dentro de cada grupo largo é uma estimativa.
construir_pop_r2020 <- function(raiz = ".", renovar_desde = Inf) {
  dicos <- dicos_mun(raiz)
  pop <- as.data.frame(nanoparquet::read_parquet(file.path(raiz, "inst", "dados", "pop.parquet")))
  m <- ine_meta(POP_MEDIA_REV)
  d_sexo <- unique(m$dim_num[m$categ_dsg == "H"])
  d_idade <- setdiff(unique(m$dim_num[grepl("anos$", m$categ_dsg)]), 1:2)
  r <- ine_dados(POP_MEDIA_REV, dim1 = codigo_ano(POP_MEDIA_REV, 2021), renovar = 2021 >= renovar_desde)
  r$geo <- geo_ine(r$geocod, dicos)
  r <- r[!is.na(r$geo), ]
  largo <- function(lim) cut(lim, c(-1, 14, 24, 64, 74, Inf), labels = c("0 - 14 anos", "15 - 24 anos", "25 - 64 anos",
                                                                         "65 - 74 anos", "75 e mais anos"))
  media <- data.frame(geo = r$geo, sexo = r[[paste0("dim_", d_sexo, "_t")]], grupo = r[[paste0("dim_", d_idade, "_t")]],
                      media = r$valor)
  media <- media[media$sexo %in% c("H", "M") & media$grupo %in% levels(largo(0)), ]
  p20 <- pop[pop$ano == 2020L, ]; p21 <- pop[pop$ano == 2021L, ]
  p20$grupo <- as.character(largo(p20$idade)); p21$grupo <- as.character(largo(p21$idade))
  g20 <- stats::aggregate(list(p20 = p20$pop), p20[c("geo", "sexo", "grupo")], sum)
  g21 <- stats::aggregate(list(p21 = p21$pop), p21[c("geo", "sexo", "grupo")], sum)
  g <- merge(merge(media, g20), g21)
  stopifnot(nrow(g) == length(unique(p20$geo)) * 2 * 5)
  g$rev <- pmax(2 * g$media - g$p21, 0)
  g$fator <- ifelse(g$p20 > 0, g$rev / g$p20, NA_real_)
  x <- merge(p20, g[c("geo", "sexo", "grupo", "rev", "fator")], by = c("geo", "sexo", "grupo"))
  # Sem população em 2020 no grupo (não acontece nos dados atuais): repartição igual.
  n_grupo <- stats::ave(x$pop, x$geo, x$sexo, x$grupo, FUN = length)
  x$pop <- ifelse(is.na(x$fator), x$rev / n_grupo, x$pop * x$fator)
  x <- x[order(x$geo, x$sexo, x$idade), c("ano", "geo", "sexo", "idade", "pop")]
  rel <- sum(x$pop[x$geo == "pt"]) / sum(p20$pop[p20$geo == "pt"]) - 1
  message("31/12/2020 revisto: Portugal ", round(sum(x$pop[x$geo == "pt"])), " (", sprintf("%+.2f%%", 100 * rel),
          " sobre a série anterior); municípios de ", sprintf("%+.1f%%", 100 * min(tapply(x$pop, x$geo, sum) / tapply(p20$pop, p20$geo, sum)[names(tapply(x$pop, x$geo, sum))] - 1)),
          " a ", sprintf("%+.1f%%", 100 * max(tapply(x$pop, x$geo, sum) / tapply(p20$pop, p20$geo, sum)[names(tapply(x$pop, x$geo, sum))] - 1)))
  escrever_pq(x, "pop_r2020", raiz)
  invisible(x)
}

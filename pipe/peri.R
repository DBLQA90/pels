# Saúde perinatal e infantil, do INE. Escreve inst/dados/peri.parquet:
#   ano, geo, medida, valor
# com as medidas
#   nv_pre      nados-vivos com menos de 37 semanas de gestação
#   nv_gest     nados-vivos com duração da gravidez conhecida
#   nv_bp       nados-vivos com menos de 2500 g
#   nv_peso     nados-vivos com peso conhecido
#   ob_neo      óbitos neonatais (menos de 28 dias)
#   ob_neop     óbitos neonatais precoces (menos de 7 dias)
#   ob_pos      óbitos pós-neonatais (28 dias a menos de 1 ano)
#   ob_peri     óbitos perinatais (fetos mortos de 28 e mais semanas e óbitos
#               com menos de 7 dias); os fetos mortos tardios são a diferença
#               ob_peri - ob_neop
# geo é o DICO, "pt" ou "pt1". Por residência da mãe. Edições como nos
# nados-vivos: NUTS 2002 até 2013, NUTS 2013 até 2020, NUTS 2024 desde 2021.

source(file.path("pipe", "ine.R"))

PERI_GESTACAO <- list("0005950" = 1995:2013, "0008084" = 2014:2020, "0012434" = 2021:2100)
PERI_PESO <- list("0005611" = 1995:2013, "0008088" = 2014:2020, "0012438" = 2021:2100)
PERI_OBITOS <- list(
  ob_neo = list("0003529" = 1996:2013, "0008174" = 2014:2020, "0012548" = 2021:2100),
  ob_neop = list("0003530" = 1996:2013, "0008175" = 2014:2020, "0012550" = 2021:2100),
  ob_pos = list("0003531" = 1996:2013, "0008176" = 2014:2020, "0012544" = 2021:2100),
  ob_peri = list("0003527" = 1996:2013, "0008173" = 2014:2020, "0012549" = 2021:2100)
)

construir_peri <- function(raiz = ".", renovar_desde = Inf) {
  mun <- utils::read.csv(file.path(raiz, "inst", "geo", "mun.csv"), encoding = "UTF-8", colClasses = "character")
  dicos <- mun$dico
  rot <- c(dicos, "pt", "pt1")
  soma <- function(r, quais, medida, a) {
    r$geo <- geo_ine(r$geocod, dicos)
    r <- r[r$geo %in% rot & quais(r$categoria), ]
    if (nrow(r) == 0) return(NULL)
    # Uma célula em branco num grupo conta como 0 só se outra do mesmo lugar tiver valor.
    v <- tapply(r$valor, r$geo, function(z) if (all(is.na(z))) NA_real_ else sum(z, na.rm = TRUE))
    data.frame(ano = as.integer(a), geo = names(v), medida = medida, valor = as.numeric(v))
  }
  servir <- function(edicoes) {
    p <- do.call(rbind, lapply(names(edicoes), function(i) {
      a <- intersect(edicoes[[i]], ine_anos(i))
      if (length(a)) data.frame(ano = a, ind = i) else NULL
    }))
    p[!duplicated(p$ano), ]
  }
  out <- list()
  # Gestação e peso: a dimensão alvo, com as outras no total.
  for (k in list(list(ed = PERI_GESTACAO, alvo = "semanas|Ignorad", sim = "^Menos de 22|^2[2-9] - |^3[0-6] - |^32 - 36",
                      med = c("nv_pre", "nv_gest")),
                 list(ed = PERI_PESO, alvo = " g( e mais)?$|Ignorad", sim = "^Menos de 500|^500 - 999|^1 [0-9]{3} - |^2 0{3} - 2 499",
                      med = c("nv_bp", "nv_peso")))) {
    pl <- servir(k$ed)
    for (j in seq_len(nrow(pl))) {
      a <- pl$ano[j]
      r <- medida_ano(pl$ind[j], a, alvo = k$alvo, renovar = a >= renovar_desde)
      out[[length(out) + 1]] <- soma(r, function(x) grepl(k$sim, x), k$med[1], a)
      out[[length(out) + 1]] <- soma(r, function(x) !x %in% ROTULOS_TOTAL & !grepl("^Ignorad", x), k$med[2], a)
    }
    message(k$med[1], ": ", nrow(pl), " anos")
  }
  for (med in names(PERI_OBITOS)) {
    pl <- servir(PERI_OBITOS[[med]])
    for (j in seq_len(nrow(pl))) {
      a <- pl$ano[j]
      r <- medida_ano(pl$ind[j], a, renovar = a >= renovar_desde)
      out[[length(out) + 1]] <- soma(r, function(x) TRUE, med, a)
    }
    message(med, ": ", nrow(pl), " anos")
  }
  x <- do.call(rbind, out)
  x <- x[order(x$medida, x$ano, x$geo), ]
  # Verificações: nada abaixo do subconjunto; Portugal na ordem de grandeza.
  w <- stats::reshape(x[x$geo == "pt", ], idvar = c("ano", "geo"), timevar = "medida", direction = "wide")
  stopifnot(all(w$valor.nv_pre <= w$valor.nv_gest, na.rm = TRUE), all(w$valor.nv_bp <= w$valor.nv_peso, na.rm = TRUE),
            all(w$valor.ob_neop <= w$valor.ob_neo, na.rm = TRUE), all(w$valor.ob_neop <= w$valor.ob_peri, na.rm = TRUE))
  message("Portugal, último ano: ", paste(names(w)[-(1:2)], unlist(w[nrow(w), -(1:2)]), collapse = ", "))
  escrever_pq(x, "peri", raiz)
  invisible(x)
}

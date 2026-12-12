# Ponderação por freguesias das ULS que repartem municípios (Lisboa, Loures,
# Porto e Gondomar). Escreve inst/dados/pesos.parquet: uni, dico, base, ano,
# peso, a parte de cada município partilhado que cabe a cada ULS.
#
# Bases (ano NA, dos Censos 2021 por freguesia, 0012364):
#   total, 15_plus, 15_64, 65_plus      a população nesses grupos
#   "0", "15", ... "75"                  cada grupo etário dos Censos
#   female_15_49, f15 ... f45            mulheres, para os nascimentos
#   mortality                            a estrutura etária ponderada pelas taxas
#                                        de mortalidade nacionais
# Bases com ano, dos registos por freguesia (desde 2014, só totais):
#   nasc  a parte dos nados-vivos desse ano (0006239, 0008234, 0012450)
#   obit  a parte dos óbitos desse ano (0005604, 0008235, 0012542)
# Um ano só conta se as freguesias desse ano forem as atuais (a soma das
# freguesias da tabela tem de dar o município todo).

source(file.path("pipe", "ine.R"))

CENSO_FREG <- "0012364"
FREG_NASC <- c("0006239", "0008234", "0012450")
FREG_OBIT <- c("0005604", "0008235", "0012542")

# Registos por freguesia de um tipo: ano, cod (DICOFRE de 6), dico, valor. A
# edição mais recente ganha nos anos em que se sobrepõem.
registos_freg <- function(edicoes, dicos, renovar = FALSE) {
  partes <- lapply(seq_along(edicoes), function(k) {
    # Um ano por pedido: a série inteira pode exceder o limite de linhas do INE.
    r <- do.call(rbind, lapply(ine_anos(edicoes[[k]]), function(a) {
      ine_dados(edicoes[[k]], dim1 = codigo_ano(edicoes[[k]], a), dim3 = "T", renovar = renovar)
    }))
    r <- r[nchar(r$geocod) %in% c(6L, 9L), ]
    cod <- ifelse(nchar(r$geocod) == 9L, paste0(substr(r$geocod, 4, 7), substr(r$geocod, 8, 9)), r$geocod)
    data.frame(ano = suppressWarnings(as.integer(as.character(r$dim_1))), cod = cod, valor = r$valor, ordem = k)
  })
  x <- do.call(rbind, partes)
  x <- x[!is.na(x$ano), ]
  x$dico <- substr(x$cod, 1, 4)
  x <- x[x$dico %in% dicos, ]
  x <- x[order(x$ano, x$cod, -x$ordem), ]
  x[!duplicated(x[c("ano", "cod")]), c("ano", "cod", "dico", "valor")]
}

construir_pesos <- function(raiz = ".", renovar = FALSE) {
  freg <- utils::read.csv(file.path(raiz, "inst", "geo", "freg.csv"), encoding = "UTF-8", colClasses = "character")
  dicos <- unique(freg$dico)

  # Censos 2021 por freguesia, grupo etário e sexo (instrução fixada no total).
  partes <- lapply(c(HM = "T", M = "2"), function(s) {
    m <- ine_meta(CENSO_FREG)
    d_sexo <- unique(m$dim_num[m$categ_dsg == "H"])
    args <- list(CENSO_FREG, dim1 = codigo_ano(CENSO_FREG, 2021), renovar = renovar)
    args[[paste0("dim", d_sexo)]] <- s
    for (d in setdiff(unique(m$dim_num), c(1L, 2L, d_sexo))) {
      rot <- m$categ_dsg[m$dim_num == d]
      if (any(grepl("anos$", rot))) next
      args[[paste0("dim", d)]] <- codigo_total(CENSO_FREG, d)
    }
    r <- do.call(ine_dados, args)
    d_idade <- setdiff(unique(m$dim_num[grepl("anos$", m$categ_dsg)]), 1:2)
    data.frame(cod = r$geocod, grupo = r[[paste0("dim_", d_idade, "_t")]], sexo = names(which(c(HM = "T", M = "2") == s)),
               pop = r$valor)
  })
  censo <- do.call(rbind, partes)
  censo <- censo[nchar(censo$cod) == 6L & censo$grupo != "Total" & substr(censo$cod, 1, 4) %in% dicos, ]
  censo$inf <- ifelse(grepl("^Menos de 15", censo$grupo), 0L, idade_inf(censo$grupo))
  falta <- setdiff(freg$cod, censo$cod)
  if (length(falta)) stop("Freguesias sem Censos: ", paste(falta, collapse = ", "), call. = FALSE)
  censo <- merge(censo, freg[c("cod", "dico", "uni")], by = "cod")

  parte <- function(x, base) {
    if (nrow(x) == 0) return(NULL)
    p <- stats::aggregate(list(p = x$pop), x[c("dico", "uni")], sum, na.rm = TRUE)
    p$peso <- p$p / stats::ave(p$p, p$dico, FUN = sum)
    data.frame(uni = p$uni, dico = p$dico, base = base, ano = NA_integer_, peso = p$peso)
  }
  hm <- censo[censo$sexo == "HM", ]
  mu <- censo[censo$sexo == "M", ]

  # Taxas de mortalidade nacionais por grupo dos Censos, do último ano com
  # óbitos por idade e população (os óbitos e a população já no armazém).
  ob <- as.data.frame(nanoparquet::read_parquet(file.path(raiz, "inst", "dados", "obit.parquet")))
  pp <- as.data.frame(nanoparquet::read_parquet(file.path(raiz, "inst", "dados", "pop.parquet")))
  anos_mun <- unique(ob$ano[grepl("^[0-9]{4}$", ob$geo)])
  a <- max(intersect(anos_mun, pp$ano))
  grupos <- sort(unique(censo$inf))
  g_de <- function(idade) grupos[findInterval(idade, grupos)]
  o <- ob[ob$ano == a & ob$geo == "pt" & ob$sexo == "HM", ]
  p <- pp[pp$ano == a & pp$geo == "pt", ]
  taxa <- tapply(o$obitos, g_de(o$idade), sum) / tapply(p$pop, g_de(p$idade), sum)
  ponderado <- hm
  ponderado$pop <- ponderado$pop * unname(taxa[as.character(ponderado$inf)])

  quotas <- rbind(
    parte(hm, "total"),
    parte(hm[hm$inf >= 15, ], "15_plus"),
    parte(hm[hm$inf >= 15 & hm$inf < 65, ], "15_64"),
    parte(hm[hm$inf >= 65, ], "65_plus"),
    parte(mu[mu$inf >= 15 & mu$inf < 50, ], "female_15_49"),
    do.call(rbind, lapply(seq(15, 45, by = 5), function(i) parte(mu[mu$inf == i, ], paste0("f", i)))),
    parte(ponderado, "mortality"),
    do.call(rbind, lapply(grupos, function(i) parte(hm[hm$inf == i, ], as.character(i))))
  )

  # Partes reais de cada ano, onde as freguesias do ano são as atuais.
  reais <- lapply(c(nasc = "nasc", obit = "obit"), function(k) {
    x <- registos_freg(if (k == "nasc") FREG_NASC else FREG_OBIT, dicos, renovar)
    tot <- stats::aggregate(list(total = x$valor, coberto = ifelse(x$cod %in% freg$cod, x$valor, 0)),
                            x[c("ano", "dico")], sum, na.rm = TRUE)
    ok <- tot[tot$total > 0 & abs(tot$coberto / tot$total - 1) < 1e-9, ]
    y <- merge(merge(x, freg[c("cod", "uni")], by = "cod"), ok[c("ano", "dico", "total")], by = c("ano", "dico"))
    w <- stats::aggregate(list(v = y$valor), y[c("ano", "dico", "uni", "total")], sum, na.rm = TRUE)
    data.frame(uni = w$uni, dico = w$dico, base = k, ano = as.integer(w$ano), peso = w$v / w$total)
  })
  pesos <- rbind(quotas, reais$nasc, reais$obit)
  stopifnot(!anyNA(pesos$uni), !anyNA(pesos$peso))
  escrever_pq(pesos, "pesos", raiz)
  invisible(pesos)
}

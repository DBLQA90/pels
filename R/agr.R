# Agregação de municípios em unidades.
#
# Cada valor é somado sobre os municípios da unidade com os pesos da sua base
# (ver geo.R). Portugal e o Continente usam a linha publicada pelo INE quando o
# ficheiro a tem, porque essa inclui acontecimentos de residência desconhecida
# que nenhum município guarda.

# tab     nome da tabela do armazém (pop, nasc, censo...)
# filtro  função(d) -> lógico, as linhas a somar
# base    nome da base de ponderação, ou função(d) -> base de cada linha
# por     colunas que ficam na saída além de uni e ano (p. ex. sexo, idade)
# Devolve data.frame(uni, ano, <por>, v); v é NA quando o ano não tem dados.
agregar <- function(tab, unis, anos, modo = "inteiro", base = "total", filtro = NULL, por = character(0), valor = NULL) {
  d <- dados(tab)
  valor <- valor %||% setdiff(names(d), c("ano", "geo", "sexo", "idade", "idade_sup"))[[1]]
  d <- linhas_anos(d, anos, tab)
  if (!is.null(filtro)) d <- linhas_df(d, which(filtro(d) %in% TRUE))
  anos <- sort(unique(anos))
  if (nrow(d) == 0) {
    out <- expand.grid(uni = unis, ano = anos, stringsAsFactors = FALSE)
    out$v <- NA_real_
    for (p in por) out[[p]] <- d[[p]][0][NA_integer_]
    return(out[c("uni", "ano", por, "v")])
  }
  bases <- if (is.function(base)) base(d) else rep(base, nrow(d))
  # Códigos inteiros (sem colar texto linha a linha).
  codigo <- function(x) match(x, unique(x))
  combinar <- function(cs) {
    k <- 1L
    for (c_ in cs) k <- (k - 1L) * max(c_) + c_
    codigo(k)
  }
  grupo <- if (length(por) > 0) combinar(lapply(d[por], codigo)) else rep(1L, nrow(d))
  mun <- geo_mun()$dico
  # Células: ano x grupo x base. Cada uma soma os seus municípios com os pesos
  # da sua base e ano; depois somam-se as bases de cada ano x grupo.
  cel <- combinar(list(match(d$ano, anos), grupo, codigo(bases)))
  pc <- which(!duplicated(cel))
  pc <- pc[order(cel[pc])]
  cel_ano <- d$ano[pc]
  cel_grupo <- grupo[pc]
  cel_base <- bases[pc]
  nc <- length(cel_ano)
  # Municípios x células.
  gi <- match(d$geo, mun)
  ok <- !is.na(gi)
  m <- matrix(0, length(mun), nc)
  if (any(ok)) {
    s <- rowsum(d[[valor]][ok], gi[ok] + length(mun) * (cel[ok] - 1L), na.rm = TRUE)
    m[as.integer(rownames(s))] <- s[, 1]
  }
  # Unidades x células: um produto por conjunto de pesos (no modo "inteiro",
  # os pesos não dependem da base nem do ano: um só).
  r <- matrix(0, length(unis), nc)
  if (ler_modo(modo)$base == "inteiro" || !any(unis %in% uni_partilhadas())) {
    r <- pesos_matriz(unis, "total", NA_integer_, modo) %*% m
  } else {
    bl <- paste(cel_ano, cel_base, sep = "\n")
    for (k in unique(bl)) {
      j <- which(bl == k)
      r[, j] <- pesos_matriz(unis, cel_base[j[1]], cel_ano[j[1]], modo) %*% m[, j, drop = FALSE]
    }
  }
  # Portugal e o Continente: a linha publicada, onde a célula a tem.
  for (u in intersect(unis, c("pt", "pt1"))) {
    i <- which(d$geo == u)
    if (length(i) == 0) next
    s <- rowsum(d[[valor]][i], cel[i], na.rm = TRUE)
    r[match(u, unis), as.integer(rownames(s))] <- s[, 1]
  }
  # Somar as bases de cada ano x grupo; os ano x grupo sem dados ficam NA.
  grupos <- sort(unique(cel_grupo))
  ag <- (match(cel_grupo, grupos) - 1L) * length(anos) + match(cel_ano, anos)
  rep_grupo <- match(grupos, grupo)
  soma <- t(rowsum(t(r), ag))
  v <- matrix(NA_real_, length(unis), length(anos) * length(grupos))
  v[, as.integer(colnames(soma))] <- soma
  # Linhas por unidade, ano e grupo.
  out <- data.frame(
    uni = rep(unis, each = length(anos) * length(grupos)),
    ano = rep(rep(anos, times = length(grupos)), times = length(unis)),
    .grupo = rep(rep(seq_along(grupos), each = length(anos)), times = length(unis)),
    v = as.vector(t(v)),
    stringsAsFactors = FALSE
  )
  for (p in por) out[[p]] <- d[[p]][rep_grupo[out$.grupo]]
  out <- out[order(match(out$uni, unis), out$ano), c("uni", "ano", por, "v"), drop = FALSE]
  rownames(out) <- NULL
  out
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Um componente agregado como matriz unidades x anos.
matriz_uni_ano <- function(x, unis, anos) {
  m <- matrix(NA_real_, length(unis), length(anos), dimnames = list(unis, as.character(anos)))
  m[cbind(match(x$uni, unis), match(x$ano, anos))] <- x$v
  m
}

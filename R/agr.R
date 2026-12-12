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
  d <- d[d$ano %in% anos, , drop = FALSE]
  if (!is.null(filtro)) d <- d[filtro(d) %in% TRUE, , drop = FALSE]
  d$.base <- if (is.function(base)) base(d) else rep(base, nrow(d))
  d$.grupo <- if (length(por) > 0) do.call(paste, c(d[por], sep = "\r")) else rep("", nrow(d))
  mun <- geo_mun()$dico
  publicadas <- intersect(unis, c("pt", "pt1"))

  blocos <- split(d, list(d$ano, d$.grupo, d$.base), drop = TRUE)
  partes <- lapply(blocos, function(b) {
    ano <- b$ano[[1]]
    v <- numeric(length(mun))
    em_mun <- b[b$geo %in% mun, , drop = FALSE]
    somas <- tapply(em_mun[[valor]], em_mun$geo, sum, na.rm = TRUE)
    v[match(names(somas), mun)] <- somas
    w <- pesos_matriz(unis, b$.base[[1]], ano, modo)
    out <- data.frame(uni = unis, ano = ano, .grupo = b$.grupo[[1]], v = as.numeric(w %*% v))
    for (u in publicadas) {
      pub <- b[[valor]][b$geo == u]
      if (length(pub) > 0) out$v[out$uni == u] <- sum(pub, na.rm = TRUE)
    }
    out
  })
  if (length(partes) == 0) {
    out <- expand.grid(uni = unis, ano = anos, stringsAsFactors = FALSE)
    out$v <- NA_real_
    for (p in por) out[[p]] <- d[[p]][0][NA_integer_]
    return(out[c("uni", "ano", por, "v")])
  }
  out <- do.call(rbind, partes)
  # Somar as bases (no caso de bases diferentes dentro de um grupo).
  out <- stats::aggregate(v ~ uni + ano + .grupo, data = out, FUN = sum)
  if (length(por) > 0) {
    chaves <- unique(d[c(".grupo", por)])
    out <- merge(out, chaves, by = ".grupo", sort = FALSE)
  }
  # Anos pedidos sem dados ficam NA.
  todos <- expand.grid(uni = unis, ano = anos, .grupo = unique(out$.grupo), stringsAsFactors = FALSE)
  out <- merge(todos, out, by = c("uni", "ano", ".grupo"), all.x = TRUE, sort = FALSE)
  if (length(por) > 0) {
    for (p in por) out[[p]] <- chaves[[p]][match(out$.grupo, chaves$.grupo)]
  }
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

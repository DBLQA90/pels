# Óbitos por idade (todas as causas), para a esperança de vida. Escreve em
# inst/dados/:
#   obit.parquet      ano, geo, sexo, idade, obitos: óbitos por grupo quinquenal,
#                     já completados (os óbitos sem idade publicada de cada
#                     município espalhados pelas idades)
#   obit_esp.parquet  ano, geo, sexo, esp: quantos desses foram espalhados
#   obit_inf.parquet  ano, geo, sexo, inf: óbitos com menos de 1 ano
#
# geo é o DICO de um município, ou o id de uma unidade quando o INE publica as
# linhas que a compõem (Portugal, Continente, NUTS, regiões e as ULS iguais a
# uma NUTS III): essa linha substitui a soma dos municípios e não tem óbitos
# espalhados.
#
# Fontes (uma chamada por ano devolve todas as áreas, sexos e idades):
#   0008206  óbitos por local de residência, sexo, idade e causa, NUTS 2013, até 2021
#   0013166  o mesmo, NUTS 2024, desde 2022
#   0008181 / 0012541  óbitos com menos de 1 ano (o total de cada município)
#   0012100  óbitos semanais por região NUTS II 2024 e grupo etário
#   0012542  óbitos por freguesia de residência (total anual)
#
# O ano mais recente, sem óbitos por causa, reconstrói-se dos óbitos semanais
# (perfil etário, repartindo as semanas que atravessam o ano pelos dias) e dos
# óbitos por freguesia (o total de cada região): só para as unidades feitas de
# regiões NUTS II inteiras, e só para ambos os sexos.

source(file.path("pipe", "ine.R"))

OBIT_EDICOES <- list("0008206" = 1991:2021, "0013166" = 2022:2100)
INF_EDICOES <- list("0008181" = 1991:2021, "0012541" = 2022:2100)
OBIT_SEMANAL <- "0012100"
OBIT_FREG <- c("0005604", "0008235", "0012542")
IDADES <- seq(0L, 85L, by = 5L)

# ------------------------------------------------------------------ leitura

dims_obit <- function(ind) {
  m <- ine_meta(ind)
  rot <- split(m$categ_dsg, m$dim_num)
  rot <- rot[!names(rot) %in% c("1", "2")]  # período e geografia (há lugares cujo nome acaba em "anos")
  dim_de <- function(padrao) as.integer(names(rot)[vapply(rot, function(x) any(grepl(padrao, x)), logical(1))])
  causa <- dim_de("^Todas as causas")
  stopifnot(length(causa) == 1)
  list(sexo = dim_de("^H$"), idade = dim_de("anos$"), causa = causa,
       todas = m$categ_cod[m$dim_num == causa & grepl("^Todas as causas", m$categ_dsg)][1])
}

# Um ano de óbitos de uma causa (por omissão todas): geocod, sexo, rótulo da
# idade, valor.
obit_bruto <- function(ind, ano, renovar = FALSE, causa = NULL) {
  d <- dims_obit(ind)
  args <- list(ind, dim1 = codigo_ano(ind, ano), renovar = renovar)
  args[[paste0("dim", d$causa)]] <- causa %||% d$todas
  r <- do.call(ine_dados, args)
  data.frame(geocod = r$geocod, sexo = r[[paste0("dim_", d$sexo, "_t")]],
             idade = r[[paste0("dim_", d$idade, "_t")]], valor = r$valor)
}

# Óbitos com menos de 1 ano por município e sexo (só a idade fixada no total).
inf_bruto <- function(ind, ano, renovar = FALSE) {
  m <- ine_meta(ind)
  rot <- split(m$categ_dsg, m$dim_num)
  d_idade <- as.integer(names(rot)[vapply(rot, function(x) any(grepl("dias|meses|Menos de", x)), logical(1))])
  d_sexo <- as.integer(names(rot)[vapply(rot, function(x) any(x == "H"), logical(1))])
  args <- list(ind, dim1 = codigo_ano(ind, ano), renovar = renovar)
  for (d in setdiff(as.integer(names(rot)), c(1L, 2L, d_sexo))) args[[paste0("dim", d)]] <- codigo_total(ind, d)
  r <- do.call(ine_dados, args)
  data.frame(geocod = r$geocod, sexo = r[[paste0("dim_", d_sexo, "_t")]], valor = r$valor)
}

# ------------------------------------------------------- idades em falta

# Completa os óbitos que um município tem sem idade publicada.
#
# Sabem-se duas coisas e ambas têm de valer: cada município sabe quantos óbitos
# lhe faltam (o total de todas as idades menos o que os grupos somam) e o país
# sabe em que idades faltam (a linha de Portugal por idade menos a soma dos
# municípios). Nenhuma das margens chega sozinha, por isso os óbitos em falta
# começam onde a população do município os torna prováveis (a sua população
# por idade às taxas nacionais, menos o que regista) e ajustam-se às duas
# margens com algumas passagens proporcionais. As linhas publicadas (Portugal,
# Continente) estão completas por idade; se não, completam-se no seu perfil.
completar_idades <- function(registo, pop, total, publicadas = c("pt", "pt1"), passagens = 20L) {
  rot <- rownames(registo)
  soma <- rowSums(registo)
  falta <- pmax(ifelse(is.na(total), soma, total) - soma, 0)
  mun <- !rot %in% publicadas
  nac <- registo["pt", ]
  buraco <- pmax(nac - colSums(registo[mun, , drop = FALSE]), 0)
  taxa <- ifelse(pop["pt", ] > 0, nac / pop["pt", ], 0)
  k <- ncol(registo)
  recurso <- if (sum(buraco) > 0) buraco / sum(buraco) else if (sum(nac) > 0) nac / sum(nac) else rep(1 / k, k)
  esperado <- pop * matrix(taxa, nrow(pop), k, byrow = TRUE)
  defice <- pmax(esperado - registo, 0)
  ds <- rowSums(defice)
  perfil <- defice / ifelse(ds > 0, ds, 1)
  if (any(ds <= 0)) perfil[ds <= 0, ] <- matrix(recurso, sum(ds <= 0), k, byrow = TRUE)
  aloc <- perfil[mun, , drop = FALSE] * falta[mun]
  alvo <- if (sum(buraco) > 0) buraco / sum(buraco) * sum(falta[mun]) else NULL
  if (!is.null(alvo) && sum(aloc) > 0) {
    for (p in seq_len(passagens)) {
      cs <- colSums(aloc)
      aloc <- aloc * matrix(ifelse(cs > 0, alvo / cs, 1), nrow(aloc), k, byrow = TRUE)
      rs <- rowSums(aloc)
      aloc <- aloc * ifelse(rs > 0, falta[mun] / rs, 1)
    }
  }
  out <- registo
  out[mun, ] <- registo[mun, , drop = FALSE] + aloc
  pub <- which(!mun)
  proprio <- registo[pub, , drop = FALSE] / pmax(soma[pub], 1)
  out[pub, ] <- registo[pub, , drop = FALSE] + proprio * falta[pub]
  list(obitos = out, esp = falta)
}

# ------------------------------------------------- totais a corrigir

# Erros do INE confirmados, corrigidos com os óbitos por freguesia. Em 2011 o
# 0008206 publica errados os óbitos de todas as causas de cinco municípios do
# Alto Alentejo (Nisa 24 contra 165 nas freguesias, Gavião 34/91, Fronteira
# 1/60, Monforte 31/49, Marvão 49/59; verificado na API em 2025-10-11). A
# linha da NUTS III (1 888) e as freguesias dão o total certo; as causas
# específicas estão certas. Nos outros municípios e anos de 1996 a 2024 as
# freguesias somam o total municipal (salvo células confidenciais).
CORRECOES_FREG <- list(list(ano = 2011L, dicos = c("1208", "1209", "1210", "1211", "1212")))

# Inteiros proporcionais a `pesos` que somam `total` (maiores restos).
repartir <- function(total, pesos) {
  total <- round(total)
  if (sum(pesos) <= 0) pesos <- rep(1, length(pesos))
  exato <- total * pesos / sum(pesos)
  out <- floor(exato)
  falta <- total - sum(out)
  if (falta > 0) { k <- order(exato - out, decreasing = TRUE)[seq_len(falta)]; out[k] <- out[k] + 1 }
  out
}

# Óbitos por freguesia somados por município (DICO) num ano.
obit_freg_mun <- function(ano, renovar = FALSE) {
  ind <- rev(OBIT_FREG)[vapply(rev(OBIT_FREG), function(i) ano %in% ine_anos(i), logical(1))][1]
  if (is.na(ind)) return(NULL)
  fr <- ine_dados(ind, dim1 = codigo_ano(ind, ano), dim3 = "T", renovar = renovar)
  fr <- fr[nchar(fr$geocod) %in% c(6L, 9L), ]
  dico <- ifelse(nchar(fr$geocod) == 9L, substr(fr$geocod, 4, 7), substr(fr$geocod, 1, 4))
  tapply(fr$valor, dico, sum, na.rm = TRUE)
}

# Substitui, nos municípios de CORRECOES_FREG, as linhas de um ano: o total é o
# das freguesias; se os homens e as mulheres publicados o somam, ficam e ambos
# os sexos é a soma; senão o total reparte-se por sexo, e cada sexo por idade,
# como nos dois anos vizinhos.
corrigir_freguesias <- function(r, ano, ind, dicos, renovar = FALSE) {
  alvo <- unlist(lapply(CORRECOES_FREG, function(k) if (k$ano == ano) k$dicos))
  if (length(alvo) == 0) return(r)
  fr <- obit_freg_mun(ano, renovar)
  viz <- do.call(rbind, lapply(c(ano - 1L, ano + 1L), function(a) {
    v <- obit_bruto(ind, a); v$geo <- geo_ine(v$geocod, dicos); v
  }))
  viz$banda <- ifelse(viz$idade %in% c("Total", "Idade ignorada"), NA_integer_, pmin(idade_inf(viz$idade) %/% 5L * 5L, 85L))
  novas <- list()
  for (d in alvo) {
    total <- fr[[d]]
    stopifnot(length(total) == 1, total > 0)
    bandas <- function(x, s) {
      y <- x[x$geo %in% d & x$sexo == s & !is.na(x$banda), ]
      v <- tapply(y$valor, factor(y$banda, IDADES), sum, na.rm = TRUE); v[is.na(v)] <- 0; as.numeric(v)
    }
    pub <- list(H = bandas(r, "H"), M = bandas(r, "M"))
    if (abs(sum(pub$H) + sum(pub$M) - total) <= 1) {
      por <- pub
    } else {
      perfil <- list(H = bandas(viz, "H"), M = bandas(viz, "M"))
      st <- repartir(total, c(sum(perfil$H), sum(perfil$M)))
      por <- list(H = repartir(st[1], perfil$H), M = repartir(st[2], perfil$M))
    }
    por$HM <- por$H + por$M
    cod <- r$geocod[match(d, r$geo)]
    message("  ", ano, " ", d, ": publicado ", sum(r$valor[r$geo %in% d & r$sexo == "HM" & r$idade == "Total"], na.rm = TRUE),
            ", freguesias ", total, " -> ", sum(por$HM))
    for (s in names(por)) {
      novas[[length(novas) + 1]] <- data.frame(geocod = cod, sexo = s, idade = c(paste(IDADES, "corrigido"), "Total"),
                                               valor = c(por[[s]], sum(por[[s]])), geo = d, banda = c(IDADES, NA_integer_))
    }
  }
  rbind(r[!r$geo %in% alvo, ], do.call(rbind, novas))
}

# Totais municipais de todas as idades por sexo, com os que o INE oculta
# («Dado confidencial») recuperados. O INE publica o total de ambos os sexos e
# deixa em branco a divisão por sexo onde é pequena (1 200 a 1 700 células por
# ano nas causas, muitas mais em 2014, quando também ocultou totais de ambos os
# sexos); sem isto, os óbitos por sexo ficavam no que as idades registam. As
# linhas das NUTS II são completas e iguais à soma dos seus municípios onde
# nenhum está em branco. Por isso, nunca abaixo do que as idades registam:
#   - um sexo em branco, o outro e ambos publicados: a diferença;
#   - ambos os sexos em branco: o resíduo da NUTS II ainda não registado,
#     repartido pelos municípios em branco pelos óbitos esperados que lhes
#     faltam (população às taxas de Portugal por idade);
#   - homens e mulheres em branco: o total do município repartido entre eles por
#     ajuste proporcional iterativo, linhas = cada total, colunas = o resíduo da
#     NUTS II por sexo, semente = óbitos esperados ainda não registados.
# Óbitos inteiros (maiores restos). Validado em 2013 ocultando os dois sexos de
# 30% dos municípios: erro de 4,5% nas células acima de 100 óbitos, menos de meio
# óbito nas de 1 ou 2.
totais_municipais <- function(r, pop_t, ano, dicos) {
  m <- r[!is.na(r$geo) & r$geo %in% dicos, ]
  cod2 <- substr(m$geocod[match(dicos, m$geo)], 1, 2)
  regiao <- stats::setNames(cod2, dicos)
  sexos <- c("HM", "H", "M")
  publicado <- sapply(sexos, function(s) {
    y <- m[m$sexo == s & m$idade == "Total", ]; y$valor[match(dicos, y$geo)]
  })
  registado <- sapply(sexos, function(s) {
    y <- m[m$sexo == s & !is.na(m$banda), ]
    v <- tapply(y$valor, factor(y$geo, dicos), sum, na.rm = TRUE); v[is.na(v)] <- 0; as.numeric(v)
  })
  esperado <- sapply(sexos, function(s) {
    pt <- r[r$geo %in% "pt" & r$sexo == s & !is.na(r$banda), ]
    d_pt <- tapply(pt$valor, factor(pt$banda, IDADES), sum, na.rm = TRUE)
    ps <- pop_t[pop_t$ano == ano & (s == "HM" | pop_t$sexo == s), ]
    pp <- tapply(ps$pop, list(factor(ps$geo, c(dicos, "pt")), factor(ps$idade, IDADES)), sum)
    pp[is.na(pp)] <- 0
    taxa <- ifelse(pp["pt", ] > 0, d_pt / pp["pt", ], 0); taxa[is.na(taxa)] <- 0
    as.numeric(pp[dicos, , drop = FALSE] %*% taxa)
  })
  rownames(publicado) <- rownames(registado) <- rownames(esperado) <- dicos
  reg <- r[nchar(r$geocod) == 2 & r$geocod != "PT" & r$idade == "Total", ]
  regional <- function(k, s) { v <- reg$valor[reg$geocod == k & reg$sexo == s]; if (length(v) == 1) v else NA_real_ }

  out <- publicado
  for (k in unique(regiao)) {
    ds <- dicos[regiao == k]
    p <- publicado[ds, , drop = FALSE]
    if (!anyNA(p) || is.na(regional(k, "HM"))) next
    g <- out[ds, , drop = FALSE]; rg <- registado[ds, , drop = FALSE]; e <- esperado[ds, , drop = FALSE]
    # Ambos os sexos em branco.
    b <- is.na(p[, "HM"])
    if (any(b)) {
      piso <- pmax(rg[b, "HM"], ifelse(is.na(p[b, "H"]), rg[b, "H"], p[b, "H"]) + ifelse(is.na(p[b, "M"]), rg[b, "M"], p[b, "M"]))
      livre <- max(regional(k, "HM") - sum(p[, "HM"], na.rm = TRUE) - sum(piso), 0)
      g[b, "HM"] <- piso + repartir(livre, pmax(e[b, "HM"] - piso, 0) + 1e-6)
    }
    # Um sexo em branco.
    so_h <- is.na(g[, "H"]) & !is.na(g[, "M"]); so_m <- is.na(g[, "M"]) & !is.na(g[, "H"])
    g[so_h, "H"] <- pmax(g[so_h, "HM"] - g[so_h, "M"], rg[so_h, "H"])
    g[so_m, "M"] <- pmax(g[so_m, "HM"] - g[so_m, "H"], rg[so_m, "M"])
    # Homens e mulheres em branco.
    dois <- is.na(g[, "H"]) & is.na(g[, "M"])
    if (any(dois)) {
      lo <- rg[dois, c("H", "M"), drop = FALSE]
      linhas <- pmax(g[dois, "HM"] - rowSums(lo), 0)
      conhecido <- c(sum(g[!dois, "H"]), sum(g[!dois, "M"]))
      precisa <- pmax(c(regional(k, "H"), regional(k, "M")) - conhecido - colSums(lo), 0)
      # Linha regional por sexo em branco (causas raras): pelos óbitos esperados.
      if (anyNA(precisa)) precisa <- colSums(pmax(e[dois, c("H", "M"), drop = FALSE] - lo, 0))
      precisa <- if (sum(precisa) > 0) precisa / sum(precisa) * sum(linhas) else rep(sum(linhas) / 2, 2)
      x <- cbind(pmax(e[dois, "H"] - lo[, 1], 0), pmax(e[dois, "M"] - lo[, 2], 0)) + 1e-6
      for (it in 1:50) {
        x <- x * ifelse(rowSums(x) > 0, linhas / rowSums(x), 0)
        cs <- colSums(x); x <- sweep(x, 2, ifelse(cs > 0, precisa / cs, 0), `*`)
      }
      x <- x * ifelse(rowSums(x) > 0, linhas / rowSums(x), 0)
      partes <- t(vapply(seq_along(linhas), function(i) repartir(linhas[i], x[i, ]), numeric(2)))
      g[dois, "H"] <- lo[, 1] + partes[, 1]
      g[dois, "M"] <- lo[, 2] + partes[, 2]
    }
    out[ds, ] <- g
  }
  out
}

# ------------------------------------------------------- linhas regionais

# As linhas regionais que compõem uma unidade: códigos do INE cuja união é a
# unidade, a menos de no máximo dois municípios somados (mais) ou retirados
# (menos), com as linhas municipais. É o que acontece com as regiões que a NUTS
# 2024 redesenhou, lidas nos códigos da NUTS 2013: o Centro de 2024 é o Centro de
# 2013 sem Oeste e Médio Tejo, mais a Sertã e Vila de Rei; o Oeste e Vale do Tejo
# são Oeste, Médio Tejo e Lezíria menos esses dois. Sem composição, NULL: a
# unidade soma os seus municípios.
compor_unidade <- function(membros, regioes) {
  cand <- regioes[vapply(regioes, function(r) {
    dentro <- sum(r %in% membros)
    dentro > 0 && length(setdiff(r, membros)) <= 2 && dentro > length(setdiff(r, membros))
  }, logical(1))]
  if (length(cand) == 0) return(NULL)
  # As maiores primeiro, sem sobreposição.
  cand <- cand[order(-vapply(cand, function(r) sum(r %in% membros), 0), -lengths(cand))]
  usadas <- character(0); cobertos <- character(0)
  for (n in names(cand)) {
    if (length(intersect(cand[[n]], cobertos)) > 0) next
    usadas <- c(usadas, n)
    cobertos <- c(cobertos, cand[[n]])
  }
  mais <- setdiff(membros, cobertos)
  menos <- setdiff(cobertos, membros)
  if (length(mais) + length(menos) > 2) return(NULL)
  list(codigos = usadas, mais = mais, menos = menos)
}

# ------------------------------------------------------------- construção

# Um ano de óbitos de uma causa (r: geocod, sexo, idade, valor, com geo e
# banda): as idades em falta completadas por município, as linhas das unidades
# feitas de linhas regionais do INE e os óbitos espalhados.
completar_ano <- function(r, a, pop_a, dicos, unidades, membros_de, sexos = c("HM", "H", "M")) {
  rot <- c(dicos, "pt", "pt1")
  tot_mun <- totais_municipais(r, pop_a, a, dicos)
  # Regiões: códigos de 1 a 3 caracteres que prefixam algum município.
  cod_mun <- unique(r$geocod[!is.na(r$geo) & !r$geo %in% c("pt", "pt1")])
  cod_reg <- unique(r$geocod[nchar(r$geocod) <= 3 & r$geocod != "PT"])
  regioes <- lapply(stats::setNames(cod_reg, cod_reg), function(k) unique(substr(cod_mun[startsWith(cod_mun, k)], 4, 7)))
  regioes <- regioes[lengths(regioes) > 0]
  obit <- esp <- list()
  for (s in sexos) {
    x <- r[r$sexo == s, ]
    registo <- matrix(0, length(rot), length(IDADES), dimnames = list(rot, IDADES))
    y <- x[x$geo %in% rot & !is.na(x$banda), ]
    if (nrow(y)) {
      v <- tapply(y$valor, list(factor(y$geo, rot), factor(y$banda, IDADES)), sum, na.rm = TRUE)
      registo[!is.na(v)] <- v[!is.na(v)]
    }
    total <- stats::setNames(rep(NA_real_, length(rot)), rot)
    tt <- x[x$idade == "Total" & x$geo %in% rot, ]
    total[tt$geo] <- tt$valor
    total[dicos] <- tot_mun[dicos, s]
    ps <- if (s == "HM") pop_a[pop_a$ano == a, ] else pop_a[pop_a$ano == a & pop_a$sexo == s, ]
    pm <- matrix(0, length(rot), length(IDADES), dimnames = list(rot, IDADES))
    v <- tapply(ps$pop, list(factor(ps$geo, rot), factor(ps$idade, IDADES)), sum)
    pm[!is.na(v)] <- v[!is.na(v)]
    cmp <- completar_idades(registo, pm, total)

    obit[[length(obit) + 1]] <- data.frame(ano = a, geo = rep(rot, length(IDADES)), sexo = s,
                                           idade = rep(IDADES, each = length(rot)), obitos = as.vector(cmp$obitos))
    esp[[length(esp) + 1]] <- data.frame(ano = a, geo = rot, sexo = s, esp = unname(cmp$esp))

    # Unidades com linhas regionais: postas ao total completado dos seus
    # municípios (as linhas regionais deixam de fora os óbitos sem idade).
    xr <- x[x$geocod %in% names(regioes) & !is.na(x$banda), ]
    for (u in unidades) {
      comp <- compor_unidade(membros_de[[u]], regioes)
      if (is.null(comp)) next
      y <- xr[xr$geocod %in% comp$codigos, ]
      linha <- tapply(y$valor, factor(y$banda, IDADES), sum, na.rm = TRUE)
      linha[is.na(linha)] <- 0
      soma_mun <- function(ds) if (length(ds)) colSums(cmp$obitos[ds, , drop = FALSE]) else 0
      alvo <- sum(soma_mun(membros_de[[u]])) - sum(soma_mun(comp$mais)) + sum(soma_mun(comp$menos))
      tem <- sum(linha)
      if (is.finite(alvo) && tem > 0 && alvo > tem) linha <- linha * alvo / tem
      linha <- linha + soma_mun(comp$mais) - soma_mun(comp$menos)
      obit[[length(obit) + 1]] <- data.frame(ano = a, geo = u, sexo = s, idade = IDADES, obitos = as.numeric(linha))
    }
  }
  list(obit = do.call(rbind, obit), esp = do.call(rbind, esp))
}

construir_obit <- function(raiz = ".", renovar_desde = Inf) {
  mun <- utils::read.csv(file.path(raiz, "inst", "geo", "mun.csv"), encoding = "UTF-8", colClasses = "character")
  uni <- utils::read.csv(file.path(raiz, "inst", "geo", "uni.csv"), encoding = "UTF-8", colClasses = "character")
  pert <- utils::read.csv(file.path(raiz, "inst", "geo", "pert.csv"), encoding = "UTF-8", colClasses = "character")
  pop_t <- as.data.frame(nanoparquet::read_parquet(file.path(raiz, "inst", "dados", "pop.parquet")))
  dicos <- mun$dico
  rot <- c(dicos, "pt", "pt1")
  unidades <- uni$id[!uni$tipo %in% c("mun", "pais", "cont")]
  membros_de <- split(pert$dico, pert$uni)

  plano <- do.call(rbind, lapply(names(OBIT_EDICOES), function(i) {
    a <- intersect(OBIT_EDICOES[[i]], ine_anos(i))
    if (length(a)) data.frame(ano = a, ind = i) else NULL
  }))
  plano_inf <- do.call(rbind, lapply(names(INF_EDICOES), function(i) {
    a <- intersect(INF_EDICOES[[i]], ine_anos(i))
    if (length(a)) data.frame(ano = a, ind = i) else NULL
  }))
  obit <- esp <- inf <- list()
  for (j in seq_len(nrow(plano))) {
    a <- plano$ano[j]; ind <- plano$ind[j]
    r <- obit_bruto(ind, a, renovar = a >= renovar_desde)
    r$geo <- geo_ine(r$geocod, dicos)
    r$banda <- ifelse(r$idade %in% c("Total", "Idade ignorada"), NA_integer_, pmin(idade_inf(r$idade) %/% 5L * 5L, 85L))
    r <- corrigir_freguesias(r, a, ind, dicos, renovar = a >= renovar_desde)
    res <- completar_ano(r, a, pop_t[pop_t$ano == a, ], dicos, unidades, membros_de)
    obit[[length(obit) + 1]] <- res$obit
    esp[[length(esp) + 1]] <- res$esp
    p_inf <- plano_inf[plano_inf$ano == a, ]
    ri <- if (nrow(p_inf)) inf_bruto(p_inf$ind, a, renovar = a >= renovar_desde) else NULL
    for (s in c("HM", "H", "M")) {
      # Óbitos com menos de 1 ano: o total publicado ou, sem ele, o grupo
      # "Menos de 1 ano" do próprio indicador.
      if (!is.null(ri)) {
        y <- ri[ri$sexo == s, ]
        y$geo <- geo_ine(y$geocod, dicos)
        y <- y[!is.na(y$geo), ]
      } else {
        y <- r[r$sexo == s & grepl("^Menos de 1", r$idade) & !is.na(r$geo), ]
      }
      vi <- tapply(ifelse(is.na(y$valor), 0, y$valor), y$geo, sum)
      vinf <- stats::setNames(rep(0, length(rot)), rot)
      vinf[intersect(names(vi), rot)] <- vi[intersect(names(vi), rot)]
      inf[[length(inf) + 1]] <- data.frame(ano = a, geo = rot, sexo = s, inf = unname(vinf))
    }
    message(a, " ", ind, " ", appendLF = FALSE)
  }
  message("")

  # Ano(s) seguinte(s): dos óbitos semanais e por freguesia.
  cal <- obit_calendario(mun, setdiff(seq(max(plano$ano) + 1L, as.integer(format(Sys.Date(), "%Y"))), plano$ano),
                         renovar_desde)
  if (!is.null(cal)) {
    regioes24 <- split(mun$dico, mun$n2_24)
    for (a in unique(cal$ano)) {
      ca <- cal[cal$ano == a, ]
      por <- function(cods) {
        y <- ca[ca$cod %in% cods, ]
        v <- tapply(y$obitos, factor(y$idade, IDADES), sum); v[is.na(v)] <- 0; as.numeric(v)
      }
      obit[[length(obit) + 1]] <- data.frame(ano = a, geo = "pt", sexo = "HM", idade = IDADES, obitos = por("PT"))
      obit[[length(obit) + 1]] <- data.frame(ano = a, geo = "pt1", sexo = "HM", idade = IDADES,
                                             obitos = por(c("11", "19", "1A", "1B", "1C", "1D", "15")))
      for (u in unidades) {
        m <- membros_de[[u]]
        rs <- unique(mun$n2_24[mun$dico %in% m])
        if (!setequal(m, mun$dico[mun$n2_24 %in% rs])) next
        obit[[length(obit) + 1]] <- data.frame(ano = a, geo = u, sexo = "HM", idade = IDADES, obitos = por(rs))
      }
      esp[[length(esp) + 1]] <- data.frame(ano = a, geo = c("pt", "pt1"), sexo = "HM", esp = 0)
      p_inf <- plano_inf[plano_inf$ano == a, ]
      if (nrow(p_inf)) {
        ri <- inf_bruto(p_inf$ind, a, renovar = a >= renovar_desde)
        ri$geo <- geo_ine(ri$geocod, dicos)
        ri <- ri[!is.na(ri$geo) & ri$sexo %in% c("HM", "H", "M"), ]
        inf[[length(inf) + 1]] <- data.frame(ano = a, geo = ri$geo, sexo = ri$sexo, inf = ifelse(is.na(ri$valor), 0, ri$valor))
      }
      message(a, " (semanais): Portugal ", round(sum(por("PT"))))
    }
  }

  obit <- do.call(rbind, obit)
  stopifnot(!anyNA(obit$obitos), !anyDuplicated(obit[c("ano", "geo", "sexo", "idade")]))
  escrever_pq(obit, "obit", raiz)
  escrever_pq(do.call(rbind, esp), "obit_esp", raiz)
  escrever_pq(do.call(rbind, inf), "obit_inf", raiz)
  invisible(obit)
}

# Óbitos por idade de um ano civil a partir dos semanais (perfil) e dos óbitos
# por freguesia (total de cada região NUTS II 2024). Portugal mantém o total
# semanal, que como a linha nacional do INE inclui os de residência
# desconhecida. Validado em 2022-2024 contra as linhas por causa: totais a
# 0,13%. Só anos com todos os dias cobertos por semanas publicadas e com os
# óbitos por freguesia.
obit_calendario <- function(mun, anos, renovar_desde = Inf) {
  if (length(anos) == 0) return(NULL)
  # O INE não serve a série inteira num pedido (excede o limite de linhas):
  # uma semana de cada vez, só as dos anos pedidos e das pontas vizinhas.
  ms <- ine_meta(OBIT_SEMANAL, renovar = TRUE)
  ms <- ms[ms$dim_num == 1, ]
  ano_sem <- suppressWarnings(as.integer(sub(".*(\\d{4})$", "\\1", ms$categ_dsg)))
  ms <- ms[ano_sem %in% c(anos - 1L, anos, anos + 1L), ]
  if (nrow(ms) == 0) return(NULL)
  sem <- do.call(rbind, lapply(ms$categ_cod, function(k) {
    ine_dados(OBIT_SEMANAL, dim1 = k, dim3 = "T", renovar = renovar_desde <= max(anos))
  }))
  per <- as.character(sem$dim_1)
  w <- data.frame(ano = as.integer(sub(".* de (\\d{4})$", "\\1", per)), semana = as.integer(sub("^(\\d+)\\..*$", "\\1", per)),
                  cod = sem$geocod, grupo = sem$dim_4_t, obitos = sem$valor)
  w <- w[!is.na(w$ano) & !is.na(w$semana), ]
  regs <- c("PT", "11", "19", "1A", "1B", "1C", "1D", "15", "20", "30")
  w <- w[w$cod %in% regs, ]
  g <- sub(" anos$", "", w$grupo)
  w$idade <- ifelse(grepl("^\\d+-\\d+$", g), pmin(as.integer(sub("-.*$", "", g)), 85L), NA_integer_)
  w$idade[g == "90 ou mais"] <- 85L
  seg <- function(a, s) { j4 <- as.Date(sprintf("%d-01-04", a)); j4 - (as.integer(format(j4, "%u")) - 1L) + 7L * (s - 1L) }
  sems <- unique(w[c("ano", "semana")])
  dias <- do.call(rbind, lapply(seq_len(nrow(sems)), function(i) {
    cal <- table(as.integer(format(seg(sems$ano[i], sems$semana[i]) + 0:6, "%Y")))
    data.frame(ano = sems$ano[i], semana = sems$semana[i], civil = as.integer(names(cal)), dias = as.integer(cal))
  }))
  fr_ind <- rev(OBIT_FREG)[vapply(rev(OBIT_FREG), function(i) any(anos %in% ine_anos(i)), logical(1))][1]
  if (is.na(fr_ind)) return(NULL)
  out <- list()
  for (a in anos) {
    dd <- dias[dias$civil == a, ]
    ndias <- as.integer(as.Date(sprintf("%d-12-31", a)) - as.Date(sprintf("%d-01-01", a))) + 1L
    if (sum(dd$dias) != ndias || !a %in% ine_anos(fr_ind)) next
    fr <- ine_dados(fr_ind, dim1 = codigo_ano(fr_ind, a), dim3 = "T", renovar = a >= renovar_desde)
    fr <- fr[nchar(fr$geocod) %in% c(6L, 9L), ]
    fr$dico <- ifelse(nchar(fr$geocod) == 9L, substr(fr$geocod, 4, 7), substr(fr$geocod, 1, 4))
    tot_reg <- tapply(fr$valor, mun$n2_24[match(fr$dico, mun$dico)], sum, na.rm = TRUE)
    y <- merge(w[!is.na(w$idade), ], dd[c("ano", "semana", "dias")], by = c("ano", "semana"))
    perfil <- stats::aggregate(list(obitos = y$obitos * y$dias / 7), y[c("cod", "idade")], sum, na.rm = TRUE)
    for (k in setdiff(regs, "PT")) {
      p <- perfil[perfil$cod == k, ]
      if (nrow(p) == 0 || is.na(tot_reg[k])) stop("Faltam dados semanais ou por freguesia para ", k, " em ", a, call. = FALSE)
      p$obitos <- p$obitos * tot_reg[[k]] / sum(p$obitos)
      out[[length(out) + 1]] <- data.frame(ano = a, cod = k, idade = p$idade, obitos = p$obitos)
    }
    p <- perfil[perfil$cod == "PT", ]
    yt <- merge(w[w$cod == "PT" & w$grupo == "Total", ], dd[c("ano", "semana", "dias")], by = c("ano", "semana"))
    tn <- sum(yt$obitos * yt$dias / 7, na.rm = TRUE)
    if (is.finite(tn) && tn > 0) p$obitos <- p$obitos * tn / sum(p$obitos)
    out[[length(out) + 1]] <- data.frame(ano = a, cod = "PT", idade = p$idade, obitos = p$obitos)
  }
  if (length(out) == 0) NULL else do.call(rbind, out)
}

# Óbitos por causa (a lista sucinta europeia de 65 causas do INE), tratados
# como os de todas as causas (completar_ano). Escreve:
#   obit_cNN.parquet        ano, geo, sexo (H/M), idade, obitos: um por causa NN
#   obit_causa_esp.parquet  ano, geo, sexo, causa, esp
#   causas.csv (inst/geo)   causa, nome: códigos e nomes do INE
# Só as células com óbitos (as outras são zero); ambos os sexos é a soma.
construir_obit_causa <- function(raiz = ".", renovar_desde = Inf, anos = NULL) {
  mun <- utils::read.csv(file.path(raiz, "inst", "geo", "mun.csv"), encoding = "UTF-8", colClasses = "character")
  uni <- utils::read.csv(file.path(raiz, "inst", "geo", "uni.csv"), encoding = "UTF-8", colClasses = "character")
  pert <- utils::read.csv(file.path(raiz, "inst", "geo", "pert.csv"), encoding = "UTF-8", colClasses = "character")
  pop_t <- as.data.frame(nanoparquet::read_parquet(file.path(raiz, "inst", "dados", "pop.parquet")))
  dicos <- mun$dico
  unidades <- uni$id[!uni$tipo %in% c("mun", "pais", "cont")]
  membros_de <- split(pert$dico, pert$uni)
  plano <- do.call(rbind, lapply(names(OBIT_EDICOES), function(i) {
    a <- intersect(OBIT_EDICOES[[i]], ine_anos(i))
    if (length(a)) data.frame(ano = a, ind = i) else NULL
  }))
  if (!is.null(anos)) plano <- plano[plano$ano %in% anos, ]
  cats <- function(ind) {
    m <- ine_meta(ind); d <- dims_obit(ind)
    x <- m[m$dim_num == d$causa & m$categ_cod != d$todas, ]
    data.frame(causa = x$categ_cod, nome = limpar(x$categ_dsg))
  }
  lista <- cats(plano$ind[nrow(plano)])
  utils::write.csv(lista, file.path(raiz, "inst", "geo", "causas.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  obit <- esp <- list()
  for (j in seq_len(nrow(plano))) {
    a <- plano$ano[j]; ind <- plano$ind[j]
    stopifnot(setequal(cats(ind)$causa, lista$causa))
    pop_a <- pop_t[pop_t$ano == a, ]
    for (k in lista$causa) {
      r <- obit_bruto(ind, a, renovar = a >= renovar_desde, causa = k)
      if (all(is.na(r$valor) | r$valor == 0)) next
      r$geo <- geo_ine(r$geocod, dicos)
      r$banda <- ifelse(r$idade %in% c("Total", "Idade ignorada"), NA_integer_, pmin(idade_inf(r$idade) %/% 5L * 5L, 85L))
      res <- tryCatch(completar_ano(r, a, pop_a, dicos, unidades, membros_de, sexos = c("H", "M")),
                      error = function(e) stop(a, " causa ", k, ": ", conditionMessage(e), call. = FALSE))
      o <- res$obit[res$obit$obitos > 0, ]
      if (nrow(o)) obit[[length(obit) + 1]] <- data.frame(o[c("ano", "geo", "sexo")], causa = k, o[c("idade", "obitos")])
      e <- res$esp[res$esp$esp > 0, ]
      if (nrow(e)) esp[[length(esp) + 1]] <- data.frame(e[c("ano", "geo", "sexo")], causa = k, esp = e$esp)
    }
    message(a, " ", ind, " ", appendLF = FALSE)
  }
  message("")
  obit <- do.call(rbind, obit)
  stopifnot(!anyNA(obit$obitos), !anyDuplicated(obit[c("ano", "geo", "sexo", "causa", "idade")]))
  # Um ficheiro por causa: a aplicação lê só as que usa.
  for (k in unique(obit$causa)) escrever_pq(obit[obit$causa == k, setdiff(names(obit), "causa")], paste0("obit_c", k), raiz)
  escrever_pq(do.call(rbind, esp), "obit_causa_esp", raiz)
  invisible(obit)
}

# Esperança de vida (I10): tábua de mortalidade abreviada (Chiang II) por
# triénio, por sexo, para qualquer unidade.
#
# Método e variância de PHEindicatormethods::phe_life_expectancy(), com o
# primeiro grupo 0-4 anos (não há grupo 0 com população correspondente): a
# fração do intervalo vivida por quem nele morre (a) vem da parte desses óbitos
# com menos de 1 ano (0,1 do ano vivido) e de 1-4 anos (2,5 anos).
# Suprime-se quando:
#   - a população é de 5000 ou menos, há grupos sem população ou mais óbitos do
#     que população;
#   - o intervalo de 95% passa de 20 anos;
#   - mais de 25% dos óbitos do triénio não tinham idade publicada por município
#     (municípios antes de 1999 e por volta de 2014);
#   - antes de 1999, a unidade tem só um de um par de municípios cujos óbitos o
#     INE registava juntos (Odivelas/Loures, Trofa/Santo Tirso, Vizela/Guimarães).
# Marca-se ‡ quando mais de 2% dos óbitos foram espalhados pelas idades.
#
# Os valores para Portugal coincidem com as tábuas do Eurostat (81,9 em
# 2017-2019); os do INE (tábuas completas, Metodologia 2007) são 0,8-0,9 anos
# mais baixos, uma diferença estável: comparáveis entre si, não com os do INE.

EV_IDADES <- seq(0L, 85L, by = 5L)
EV_LARGURAS <- c(rep(5, length(EV_IDADES) - 1L), NA)
EV_POP_MIN <- 5000
EV_ESPALHADOS_SUPRIME <- 0.25
EV_ESPALHADOS_MARCA <- 0.02
EV_PARES <- list(c("1107", "1116"), c("1314", "1318"), c("0308", "0314")) # Loures/Odivelas, Santo Tirso/Trofa, Guimarães/Vizela

tabua_abreviada <- function(obitos, pop, larguras, a) {
  k <- length(obitos)
  falha <- function(razao) list(e = rep(NA_real_, k), se = rep(NA_real_, k), razao = razao)
  if (anyNA(obitos) || anyNA(pop)) return(falha("sem dados"))
  if (any(pop <= 0)) return(falha("população nula num grupo etário"))
  if (sum(pop) <= EV_POP_MIN) return(falha("população igual ou inferior a 5000"))
  if (any(obitos > pop)) return(falha("mais óbitos do que população"))
  m <- obitos / pop
  n <- larguras
  n[k] <- 2 / m[k]
  q <- ifelse(obitos <= pop / n / a, m * n / (1 + m * n * (1 - a)), 1)
  q[k] <- 1
  l <- numeric(k)
  l[1] <- 100000
  for (i in 2:k) l[i] <- l[i - 1] * (1 - q[i - 1])
  d <- l - c(l[-1], 0)
  L <- numeric(k)
  L[-k] <- n[-k] * (l[-1] + a[-k] * d[-k])
  L[k] <- l[k] / m[k]
  Tx <- rev(cumsum(rev(L)))
  e <- ifelse(l == 0, 0, Tx / l)
  vq <- ifelse(d == 0, 0, q^2 * (1 - q) / obitos)
  vq[k] <- 4 / (obitos[k] * m[k]^2)
  w <- numeric(k)
  w[-k] <- vq[-k] * l[-k]^2 * ((1 - a[-k]) * n[-k] + e[-1])^2
  w[k] <- (l[k] / 2)^2 * vq[k]
  list(e = e, se = sqrt(rev(cumsum(rev(w))) / l^2), razao = "")
}

# Óbitos de um ano por grupo etário (matriz unidades x grupos), óbitos
# espalhados e óbitos com menos de 1 ano, por unidade. Com `causa`, os de uma
# causa da lista sucinta (mort.R); sem óbitos com menos de 1 ano.
obitos_ano <- function(unis, ano, sexo, modo, causa = NULL) {
  if (is.null(causa)) {
    d <- linhas_anos(dados("obit"), ano, "obit")
    d <- linhas_df(d, which(d$sexo == sexo))
  } else {
    d <- linhas_causa(causa, ano, sexo)
  }
  mun <- geo_mun()$dico
  bandas <- as.character(EV_IDADES)
  V <- matrix(0, length(mun), length(bandas), dimnames = list(mun, bandas))
  dm <- d[d$geo %in% mun, , drop = FALSE]
  # Nas causas só se guardam as células com óbitos: o ano existe se a causa
  # foi publicada nesse ano, mesmo sem óbitos.
  tem_mun <- if (is.null(causa)) nrow(dm) > 0 else ano %in% anos_causa()
  if (tem_mun) V[cbind(match(dm$geo, mun), match(as.character(dm$idade), bandas))] <- dm$obitos
  tot <- rowSums(V)

  out <- matrix(NA_real_, length(unis), length(bandas), dimnames = list(unis, bandas))
  if (tem_mun) {
    # Ponderação por freguesias: o censo dá a forma por idades (pesos de cada
    # grupo etário), os registos de óbitos do ano dão o nível (parte real da ULS
    # nos óbitos do município).
    Wb <- lapply(EV_IDADES, function(i) pesos_matriz(unis, base_banda(i), NA_integer_, modo))
    alvo <- pesos_matriz(unis, "obit", ano, modo)
    implicito <- Reduce(`+`, lapply(seq_along(bandas), function(j) Wb[[j]] * rep(V[, j], each = length(unis))))
    escala <- ifelse(implicito > 0, alvo * rep(tot, each = length(unis)) / implicito, 1)
    for (j in seq_along(bandas)) out[, j] <- (Wb[[j]] * escala) %*% V[, j]
  }
  esp_t <- if (is.null(causa)) dados("obit_esp") else esp_causa(causa, sexo)
  esp_t <- esp_t[esp_t$ano == ano & esp_t$sexo == sexo, , drop = FALSE]
  e_m <- stats::setNames(numeric(length(mun)), mun)
  em <- esp_t[esp_t$geo %in% mun, , drop = FALSE]
  e_m[em$geo] <- em$esp
  esp <- as.numeric(pesos_matriz(unis, "obit", ano, modo) %*% e_m)
  inf_t <- if (is.null(causa)) dados("obit_inf") else data.frame(ano = integer(0), geo = character(0), sexo = character(0), inf = numeric(0))
  inf_t <- inf_t[inf_t$ano == ano & inf_t$sexo == sexo, , drop = FALSE]
  i_m <- stats::setNames(numeric(length(mun)), mun)
  im <- inf_t[inf_t$geo %in% mun, , drop = FALSE]
  i_m[im$geo] <- im$inf
  inf <- as.numeric(pesos_matriz(unis, "nasc", ano, modo) %*% i_m)

  # Linhas publicadas da própria unidade: substituem a soma dos municípios.
  for (k in seq_along(unis)) {
    u <- unis[k]
    pub <- d[d$geo == u, , drop = FALSE]
    if (nrow(pub) > 0) {
      out[k, ] <- 0
      out[k, match(as.character(pub$idade), bandas)] <- pub$obitos
      esp_u <- esp_t$esp[esp_t$geo == u]
      esp[k] <- if (length(esp_u) > 0) esp_u else 0
    }
    inf_u <- inf_t$inf[inf_t$geo == u]
    if (length(inf_u) > 0 && inf_u > 0) inf[k] <- inf_u
  }
  list(obitos = out, esp = esp, inf = inf)
}

# Anos-pessoa de cada ano: média das populações a 31/12 do ano anterior e do
# próprio, por grupo etário (o próprio, se não houver o anterior). Uma só
# agregação para todos os anos pedidos.
anos_pessoa <- function(unis, anos, sexo, modo, base2020 = BASE_2020_PADRAO) {
  todos <- sort(unique(c(anos, anos - 1L)))
  ler <- function(tab, aa) {
    y <- agregar(tab, unis, aa, modo, function(d) base_banda(d$idade), filtro_sexo(sexo), por = "idade")
    y[!is.na(y$idade), , drop = FALSE]
  }
  x <- ler("pop", todos)
  # A base de 2021 (ver BASES_2020 em ind.R).
  q <- ANO_QUEBRA_POP
  rev <- if (base2020 == "revista" && q %in% anos) { exigir_pop_r2020(); ler("pop_r2020", q - 1L) }
  por_ano <- function(a, y = x[x$ano == a, , drop = FALSE]) {
    m <- matrix(NA_real_, length(unis), length(EV_IDADES), dimnames = list(unis, as.character(EV_IDADES)))
    if (nrow(y) > 0) m[cbind(match(y$uni, unis), match(as.character(y$idade), colnames(m)))] <- y$v
    m
  }
  stats::setNames(lapply(anos, function(a) {
    agora <- por_ano(a)
    if (a == q && base2020 == "quebra") return(agora * NA_real_)
    antes <- por_ano(a - 1L)
    # Sem o 31/12/2020 revisto numa célula, fica o da série anterior.
    if (a == q && !is.null(rev)) { r <- por_ano(a - 1L, rev); antes[is.finite(r)] <- r[is.finite(r)] }
    if (all(is.na(antes)) || all(antes == 0, na.rm = TRUE)) antes <- agora
    (agora + antes) / 2
  }), as.character(anos))
}

ev_anos <- function() {
  em_cache("ev:anos", function() {
    o <- sort(unique(dados("obit")$ano))
    p <- sort(unique(dados("pop")$ano))
    ok <- intersect(o, p)
    ok[vapply(ok, function(y) all(c(y - 1L, y - 2L) %in% ok), logical(1))]
  })
}

calcular_ev <- function(unis, anos, modo = "inteiro", sexo = "HM", idade = 0L, conf = 0.95, base2020 = BASE_2020_PADRAO) {
  z <- stats::qnorm(1 - (1 - conf) / 2)
  z95 <- stats::qnorm(0.975)
  i_idade <- match(idade, EV_IDADES)
  inteira <- pesos_matriz(unis, "total", NA_integer_, modo_inteiro(modo)) > 0
  anos <- as.integer(anos)
  precisos <- sort(unique(unlist(lapply(intersect(anos, ev_anos()), function(f) seq.int(f - 2L, f)))))
  ob_todos <- stats::setNames(lapply(precisos, function(y) obitos_ano(unis, y, sexo, modo)), as.character(precisos))
  ap_todos <- if (length(precisos) > 0) anos_pessoa(unis, precisos, sexo, modo, base2020) else list()
  linhas <- lapply(anos, function(fim) {
    vazio <- data.frame(uni = unis, ano = fim, valor = NA_real_, li = NA_real_, ls = NA_real_,
                        num = NA_real_, den = NA_real_, marca = "", razao = "sem dados", stringsAsFactors = FALSE)
    if (!fim %in% ev_anos()) return(vazio)
    janela <- seq.int(fim - 2L, fim)
    if (base2020 == "quebra" && ANO_QUEBRA_POP %in% janela) { vazio$razao <- RAZAO_QUEBRA_POP; return(vazio) }
    ob <- ob_todos[as.character(janela)]
    obitos <- Reduce(`+`, lapply(ob, `[[`, "obitos"))
    esp <- Reduce(`+`, lapply(ob, `[[`, "esp"))
    inf <- Reduce(`+`, lapply(ob, `[[`, "inf"))
    ap <- Reduce(`+`, ap_todos[as.character(janela)])
    res <- lapply(seq_along(unis), function(k) {
      primeiro <- obitos[k, 1]
      parte_inf <- if (is.finite(primeiro) && primeiro > 0) min(inf[k], primeiro) / primeiro else 1
      a <- c((parte_inf * 0.1 + (1 - parte_inf) * 2.5) / 5, rep(0.5, length(EV_IDADES) - 1L))
      tabua_abreviada(obitos[k, ], ap[k, ], EV_LARGURAS, a)
    })
    valor <- vapply(res, function(t) t$e[[i_idade]], numeric(1))
    se <- vapply(res, function(t) t$se[[i_idade]], numeric(1))
    razao <- vapply(res, `[[`, character(1), "razao")
    total <- rowSums(obitos)
    largo <- !is.na(se) & z95 * se > 10
    razao[largo] <- "intervalo de confiança superior a 20 anos"
    parte_esp <- ifelse(is.finite(total) & total > 0, esp / total, 0)
    suprime <- parte_esp > EV_ESPALHADOS_SUPRIME
    razao[suprime] <- "mais de 25% dos óbitos do triénio sem idade publicada por município"
    conjunto <- rep(FALSE, length(unis))
    if (min(janela) <= 1998L) {
      for (par in EV_PARES) conjunto <- conjunto | xor(inteira[, par[1]], inteira[, par[2]])
    }
    razao[conjunto] <- "óbitos registados no município de origem (criado em 1998)"
    valor[largo | suprime | conjunto | !is.finite(valor)] <- NA_real_
    data.frame(uni = unis, ano = fim, valor = valor,
               li = ifelse(is.na(valor), NA_real_, valor - z * se), ls = ifelse(is.na(valor), NA_real_, valor + z * se),
               num = unname(total), den = unname(rowSums(ap)),
               marca = ifelse(!is.na(valor) & total > 0 & esp / total > EV_ESPALHADOS_MARCA, "‡", ""),
               razao = ifelse(is.na(valor), razao, ""), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, linhas)
  out[order(match(out$uni, unis), out$ano), , drop = FALSE]
}

# Risco de morrer antes dos 5 anos (5q0), por 1000: a probabilidade do grupo
# 0-4 anos da mesma tábua abreviada do triénio, q = 5m / (1 + 5m(1 - a)), com a
# fração vivida (a) dos óbitos com menos de 1 ano. Intervalo de confiança: o de
# Poisson dos óbitos, passado pela mesma transformação (crescente em m). As
# supressões e marcas são as da esperança de vida, menos as que dependem da
# tábua inteira (população total e largura do intervalo).
calcular_q5 <- function(unis, anos, modo = "inteiro", sexo = "HM", conf = 0.95, base2020 = BASE_2020_PADRAO) {
  inteira <- pesos_matriz(unis, "total", NA_integer_, modo_inteiro(modo)) > 0
  anos <- as.integer(anos)
  precisos <- sort(unique(unlist(lapply(intersect(anos, ev_anos()), function(f) seq.int(f - 2L, f)))))
  ob_todos <- stats::setNames(lapply(precisos, function(y) obitos_ano(unis, y, sexo, modo)), as.character(precisos))
  ap_todos <- if (length(precisos) > 0) anos_pessoa(unis, precisos, sexo, modo, base2020) else list()
  linhas <- lapply(anos, function(fim) {
    vazio <- data.frame(uni = unis, ano = fim, valor = NA_real_, li = NA_real_, ls = NA_real_,
                        num = NA_real_, den = NA_real_, marca = "", razao = "sem dados", stringsAsFactors = FALSE)
    if (!fim %in% ev_anos()) return(vazio)
    janela <- seq.int(fim - 2L, fim)
    if (base2020 == "quebra" && ANO_QUEBRA_POP %in% janela) { vazio$razao <- RAZAO_QUEBRA_POP; return(vazio) }
    ob <- ob_todos[as.character(janela)]
    d <- Reduce(`+`, lapply(ob, function(o) o$obitos[, 1]))
    esp <- Reduce(`+`, lapply(ob, `[[`, "esp"))
    total <- Reduce(`+`, lapply(ob, function(o) rowSums(o$obitos)))
    inf <- Reduce(`+`, lapply(ob, `[[`, "inf"))
    p <- Reduce(`+`, ap_todos[as.character(janela)])[, 1]
    parte_inf <- ifelse(is.finite(d) & d > 0, pmin(inf, d) / d, 1)
    a <- (parte_inf * 0.1 + (1 - parte_inf) * 2.5) / 5
    q <- function(m) 5 * m / (1 + 5 * m * (1 - a))
    ic <- ic_poisson(d, conf)
    ok <- is.finite(p) & p > 0 & is.finite(d) & d <= p
    valor <- ifelse(ok, q(d / p) * 1000, NA_real_)
    li <- ifelse(ok, q(ic$li / p) * 1000, NA_real_)
    ls <- ifelse(ok, pmin(q(ic$ls / p) * 1000, 1000), NA_real_)
    razao <- ifelse(ok, "", ifelse(!is.finite(d), "sem dados", "sem população de 0-4 anos"))
    parte_esp <- ifelse(is.finite(total) & total > 0, esp / total, 0)
    razao[parte_esp > EV_ESPALHADOS_SUPRIME] <- "mais de 25% dos óbitos do triénio sem idade publicada por município"
    if (min(janela) <= 1998L) {
      conjunto <- rep(FALSE, length(unis))
      for (par in EV_PARES) conjunto <- conjunto | xor(inteira[, par[1]], inteira[, par[2]])
      razao[conjunto] <- "óbitos registados no município de origem (criado em 1998)"
    }
    sup <- nzchar(razao)
    valor[sup] <- NA_real_; li[sup] <- NA_real_; ls[sup] <- NA_real_
    data.frame(uni = unis, ano = fim, valor = valor, li = li, ls = ls, num = unname(d), den = unname(p),
               marca = ifelse(!sup & parte_esp > EV_ESPALHADOS_MARCA, "‡", ifelse(!sup & d < POUCOS_OBITOS, "*", "")),
               razao = razao, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, linhas)
  out[order(match(out$uni, unis), out$ano), , drop = FALSE]
}

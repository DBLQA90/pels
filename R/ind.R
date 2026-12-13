# Cálculo dos indicadores a partir dos componentes agregados.
#
# Cada indicador é uma razão de somas: os componentes (população por grupo,
# nados-vivos...) somam-se sobre os municípios da unidade e só depois se
# dividem. Fazer a média de taxas municipais pesaria uma aldeia como uma cidade.
#
# Os componentes de população são ponderados, no modo "freguesias", pela base
# do seu grupo etário; os nados-vivos pela parte real de cada ano (ver geo.R).

filtro_sexo <- function(sexo) {
  if (identical(sexo, "HM")) return(function(d) rep(TRUE, nrow(d)))
  function(d) d$sexo == sexo
}

e_filtros <- function(...) {
  fs <- Filter(Negate(is.null), list(...))
  function(d) Reduce(`&`, lapply(fs, function(f) f(d)))
}

base_banda <- function(idade) {
  # Pelos valores distintos (a tabela tem dezenas de milhares de linhas e só
  # uns 20 grupos etários).
  u <- unique(idade)
  b <- ifelse(u < 15, "0", ifelse(u >= 75, "75", as.character(u %/% 5 * 5)))
  b[match(idade, u)]
}

# Um componente, como matriz unidades x anos. `tab_pop` troca a tabela da
# população (pop_r2020: o 31/12/2020 na base revista, ver media_anual).
componente <- function(nome, unis, anos, modo = "inteiro", sexo = "HM", tab_pop = "pop") {
  fs <- filtro_sexo(sexo)
  pop <- function(f, base) agregar(tab_pop, unis, anos, modo, base, e_filtros(fs, f))
  x <- switch(
    nome,
    pop_total = pop(NULL, "total"),
    pop_0_14 = pop(function(d) d$idade < 15, "0"),
    pop_15_64 = pop(function(d) d$idade >= 15 & d$idade < 65, "15_64"),
    pop_65_mais = pop(function(d) d$idade >= 65, "65_plus"),
    pop_75_mais = pop(function(d) d$idade >= 75, "75"),
    nados = agregar("nasc", unis, anos, modo, "nasc", function(d) is.na(d$idade)),
    desemp = agregar("iefp", unis, anos, modo, "15_64", fs),
    censo_pop = agregar("censo", unis, anos, modo, "total", function(d) is.na(d$idade)),
    censo_10_mais = agregar("censo", unis, anos, modo, "total", function(d) !is.na(d$idade) & d$idade >= 10),
    {
      if (grepl("^pop_f_[0-9]+$", nome)) {
        g <- as.integer(sub("^pop_f_", "", nome))
        agregar(tab_pop, unis, anos, modo, paste0("f", g), function(d) d$sexo == "M" & d$idade == g)
      } else if (grepl("^nados_m_[0-9]+$", nome)) {
        g <- as.integer(sub("^nados_m_", "", nome))
        # Mães com menos de 15 anos contam em 15-19 e as de 50 e mais em 45-49,
        # como no INE.
        agregar("nasc", unis, anos, modo, "nasc", function(d) !is.na(d$idade) & pmin(pmax(d$idade, 15L), 45L) == g)
      } else {
        stop("Componente desconhecido: ", nome, call. = FALSE)
      }
    }
  )
  matriz_uni_ano(x, unis, anos)
}

# ---------------------------------------------------------------- intervalos
ic_poisson <- function(eventos, conf = 0.95) {
  a <- 1 - conf
  n <- round(eventos)
  li <- ifelse(is.na(n), NA_real_, ifelse(n == 0, 0, stats::qgamma(a / 2, pmax(n, 1e-12))))
  ls <- ifelse(is.na(n), NA_real_, stats::qgamma(1 - a / 2, n + 1))
  list(li = li, ls = ls)
}

ic_binomial <- function(sucessos, ensaios, conf = 0.95) {
  a <- 1 - conf
  n <- round(ensaios)
  x <- pmin(round(sucessos), n)
  ok <- !is.na(x) & !is.na(n) & n > 0
  li <- ls <- x # mantém as dimensões (matriz unidades x anos)
  li[] <- NA_real_; ls[] <- NA_real_
  li[ok] <- ifelse(x[ok] == 0, 0, stats::qbeta(a / 2, pmax(x[ok], 1e-12), n[ok] - x[ok] + 1))
  ls[ok] <- ifelse(x[ok] == n[ok], 1, stats::qbeta(1 - a / 2, x[ok] + 1, pmax(n[ok] - x[ok], 1e-12)))
  list(li = li * 100, ls = ls * 100)
}

razao <- function(num, den, mult) ifelse(is.finite(num) & is.finite(den) & den > 0, num / den * mult, NA_real_)

# Base da população média de 2021, na quebra de série das estimativas: a série
# revista do INE (0012918) começa em 2021, e o 31/12/2020 que a precede só
# existe na série anterior (0008273). Escolha do utilizador:
#   revista   o 31/12/2020 na base revista, deduzido da população média de 2021
#             que o INE publica (pipe/dem.R, construir_pop_r2020); é o que o INE
#             faz, e as taxas de 2021 coincidem com as publicadas;
#   anterior  o 31/12/2020 da série anterior: 2021 mistura as duas séries;
#   quebra    sem valores em 2021 nos indicadores que precisam da média 2020/2021
#             (e na esperança de vida dos triénios que incluem 2021).
BASES_2020 <- c("Revista (como o INE)" = "revista", "Série anterior" = "anterior", "Sem valores em 2021" = "quebra")
BASE_2020_PADRAO <- "revista"
ANO_QUEBRA_POP <- 2021L
RAZAO_QUEBRA_POP <- "quebra de série da população 2020/2021 (escolha «sem valores em 2021»)"

# População média do ano: média das estimativas a 31/12 do ano anterior e do
# próprio, como o INE nas taxas brutas. O primeiro ano da série usa a sua.
# `rev2020` é o 31/12/2020 na base revista (um valor por unidade), usado na
# média de 2021 com base2020 = "revista".
media_anual <- function(m, base2020 = BASE_2020_PADRAO, rev2020 = NULL) {
  antes <- cbind(NA_real_, m[, -ncol(m), drop = FALSE])
  colnames(antes) <- colnames(m)
  k <- as.character(ANO_QUEBRA_POP)
  # Sem o 31/12/2020 revisto para uma unidade, fica o da série anterior.
  if (k %in% colnames(m) && base2020 == "revista" && !is.null(rev2020)) antes[, k] <- ifelse(is.finite(rev2020), rev2020, antes[, k])
  out <- ifelse(is.finite(antes), (m + antes) / 2, m)
  if (k %in% colnames(m) && base2020 == "quebra") out[, k] <- NA_real_
  dimnames(out) <- dimnames(m)
  out
}

# Indicadores que dividem pela população média do ano (os que a escolha muda).
# Taxas padronizadas pela idade, por causa: todas as idades e por intervalo.
IND_TMP <- c("tmp", "tmp75", "tmp65", "tmp65m")
# Mortalidade < 65 anos relacionada com um consumo: a escolha de causas é fixa
# (RELACIONADAS em mort.R).
IND_RELACIONADAS <- c(tabaco65 = "tabaco", alcool65 = "alcool")

RAZAO_SO_CONTINENTE <- "o IEFP só publica os municípios do Continente"

IND_MEDIA_POP <- c("desemp", "tbn", "isf", "ev", "ev65", "q5", "tbm", "tmp", "tmp75", "tmp65", "tmp65m", "evitavel", "tabaco65", "alcool65", "avpp", "farmacias", "camas", "rsi", "residuos", "residuos_sel")

TEXTO_BASES_2020 <- c(
  revista = paste("Na média de 2021, o 31/12/2020 está na base revista, deduzido da população média de 2021 que o INE publica;",
                  "é o que o INE faz, e a taxa bruta de natalidade de 2021 coincide com a publicada. Nos indicadores por idade",
                  "(fecundidade, esperança de vida, taxas padronizadas), a repartição por idades dentro de cada grupo largo do",
                  "31/12/2020 revisto é estimada com a da série anterior."),
  anterior = paste("Na média de 2021, o 31/12/2020 é o da série anterior: 2021 mistura as duas séries e difere do INE",
                   "(a revisão muda a população de 2020 entre -16% e +15% conforme o município)."),
  quebra = paste("Sem valores em 2021 nos indicadores que precisam da população média 2020/2021",
                 "(na esperança de vida, nos triénios que incluem 2021).")
)

# Nota sobre a base de 2021, se o indicador a usa e o período inclui 2021 (na
# esperança de vida, um triénio com 2021).
nota_base2020 <- function(id, base2020, anos) {
  if (!id %in% IND_MEDIA_POP) return(NULL)
  j <- ind_info(id)$janela
  alcance <- if (!is.na(j) && as.integer(j) > 1) ANO_QUEBRA_POP + seq_len(as.integer(j)) - 1L else ANO_QUEBRA_POP
  if (!any(alcance %in% anos)) return(NULL)
  base2020 <- base2020 %||% BASE_2020_PADRAO
  paste0("População média de 2021, base ", minuscula(names(BASES_2020)[match(base2020, BASES_2020)]), ": ", TEXTO_BASES_2020[[base2020]])
}

# Componente de população em média anual, com a base de 2021 escolhida.
media_componente <- function(nome, unis, anos, modo, sexo, base2020) {
  m <- componente(nome, unis, anos, modo, sexo)
  rev <- if (base2020 == "revista" && ANO_QUEBRA_POP %in% anos) {
    exigir_pop_r2020()
    componente(nome, unis, ANO_QUEBRA_POP - 1L, modo, sexo, tab_pop = "pop_r2020")[, 1]
  }
  media_anual(m, base2020, rev)
}

# ---------------------------------------------------------------- indicadores
# Devolve data.frame(uni, ano, valor, li, ls, num, den).
calcular <- function(id, unis, anos, modo = "inteiro", sexo = "HM", conf = 0.95, base2020 = BASE_2020_PADRAO, causa = NULL) {
  anos <- sort(unique(as.integer(anos)))
  base2020 <- match.arg(base2020, BASES_2020)
  if (id == "q5") return(calcular_q5(unis, anos, modo, sexo, conf, base2020))
  if (id %in% c("ev", "ev65")) return(calcular_ev(unis, anos, modo, sexo, if (id == "ev65") 65L else 0L, conf, base2020))
  if (id %in% IND_CSP) return(calcular_csp(id, unis, anos))
  if (id %in% c(IND_TMP, names(IND_RELACIONADAS), "evitavel", "avpp", "mort_prop", "mort_prop75")) {
    causa <- if (id %in% names(IND_RELACIONADAS)) IND_RELACIONADAS[[id]] else causa %||% causa_padrao(id)
    out <- switch(id,
                  tmp = taxa_padronizada(unis, anos, sexo, modo, causa, Inf, conf, base2020),
                  tmp75 = , evitavel = taxa_padronizada(unis, anos, sexo, modo, causa, 75L, conf, base2020),
                  tmp65 = , tabaco65 = , alcool65 = taxa_padronizada(unis, anos, sexo, modo, causa, 65L, conf, base2020),
                  tmp65m = taxa_padronizada(unis, anos, sexo, modo, causa, Inf, conf, base2020, desde = 65L),
                  avpp = avpp(unis, anos, sexo, modo, causa, base2020),
                  mort_prop = mort_proporcional(unis, anos, modo, causa, Inf, conf),
                  mort_prop75 = mort_proporcional(unis, anos, modo, causa, 75L, conf))
    # Antes de 1999, os óbitos de Odivelas, Trofa e Vizela estão no município de origem.
    if (is.null(out$razao)) out$razao <- ""
    pp <- parte_de_par(unis, modo)
    if (any(pp)) {
      q <- out$uni %in% unis[pp] & out$ano - 2L <= ULTIMO_ANO_PARES
      out$valor[q] <- NA_real_; out$li[q] <- NA_real_; out$ls[q] <- NA_real_; out$marca[q] <- ""
      out$razao[q] <- RAZAO_PARES
    }
    if (base2020 == "quebra" && id %in% c(IND_TMP, names(IND_RELACIONADAS), "evitavel", "avpp")) {
      q <- out$ano %in% (ANO_QUEBRA_POP + 0:2)
      out$valor[q] <- NA_real_; out$li[q] <- NA_real_; out$ls[q] <- NA_real_; out$marca[q] <- ""
      if (is.null(out$razao)) out$razao <- ""
      out$razao[q] <- RAZAO_QUEBRA_POP
    }
    return(out[order(match(out$uni, unis), out$ano), , drop = FALSE])
  }
  # Cada ano e o anterior, para a população média (os anos pedidos podem não ser seguidos).
  ext <- sort(unique(c(anos, anos - 1L)))
  comp <- function(nome, s = sexo) componente(nome, unis, ext, modo, s)
  media <- function(nome, s = sexo) media_componente(nome, unis, ext, modo, s, base2020)
  usa_media <- FALSE
  # Motivo de cada valor em falta (unidades x anos); "" sem motivo.
  motivo <- matrix("", length(unis), length(anos), dimnames = list(unis, as.character(anos)))
  pares <- function(janela = 1L) {
    p <- parte_de_par(unis, modo)
    if (!any(p)) return(NULL)
    afetados <- anos[anos - janela + 1L <= ULTIMO_ANO_PARES]
    if (length(afetados)) motivo[p, as.character(afetados)] <<- RAZAO_PARES
  }
  num <- den <- li <- ls <- marcas <- NULL
  val <- switch(
    id,
    pop = comp("pop_total"),
    pct_0_14 = { num <- comp("pop_0_14"); den <- comp("pop_total"); razao(num, den, 100) },
    pct_15_64 = { num <- comp("pop_15_64"); den <- comp("pop_total"); razao(num, den, 100) },
    pct_65_mais = { num <- comp("pop_65_mais"); den <- comp("pop_total"); razao(num, den, 100) },
    pct_75_mais = { num <- comp("pop_75_mais"); den <- comp("pop_total"); razao(num, den, 100) },
    ind_env = { num <- comp("pop_65_mais"); den <- comp("pop_0_14"); razao(num, den, 100) },
    ind_dep_jov = { num <- comp("pop_0_14"); den <- comp("pop_15_64"); razao(num, den, 100) },
    ind_dep_ido = { num <- comp("pop_65_mais"); den <- comp("pop_15_64"); razao(num, den, 100) },
    nados = {
      v <- comp("nados", "HM")
      ic <- ic_poisson(v, conf); li <- ic$li; ls <- ic$ls
      v
    },
    tbn = {
      num <- comp("nados", "HM"); den <- media("pop_total", "HM"); usa_media <- TRUE
      ic <- ic_poisson(num, conf)
      li <- razao(ic$li, den, 1000); ls <- razao(ic$ls, den, 1000)
      razao(num, den, 1000)
    },
    isf = {
      # Soma das taxas de fecundidade dos sete grupos quinquenais 15-49, vezes
      # cinco; mulheres a meio do ano. Reproduz o índice publicado pelo INE.
      usa_media <- TRUE
      taxas <- lapply(seq(15L, 45L, by = 5L), function(g) {
        razao(comp(paste0("nados_m_", g), "HM"), media(paste0("pop_f_", g), "HM"), 1)
      })
      Reduce(`+`, taxas) * 5
    },
    obitos = {
      v <- obitos_matriz(unis, ext, sexo, modo)$tot
      ic <- ic_poisson(v, conf); li <- ic$li; ls <- ic$ls
      pares()
      v
    },
    tbm = {
      num <- obitos_matriz(unis, ext, sexo, modo)$tot; den <- media("pop_total"); usa_media <- TRUE
      ic <- ic_poisson(num, conf)
      li <- razao(ic$li, den, 1000); ls <- razao(ic$ls, den, 1000)
      pares()
      razao(num, den, 1000)
    },
    mi = {
      # Triénio terminado no ano: óbitos com menos de 1 ano / nados-vivos. Desde
      # 1996, neonatais + pós-neonatais (por residência da mãe), que por
      # município são mais completos do que o grupo "menos de 1 ano" dos óbitos
      # por causa (2000: 651 contra 571, Portugal 662); antes, este.
      tri <- seq.int(min(anos) - 2L, max(anos))
      inf_ob <- obitos_matriz(unis, tri, "HM", modo)$inf
      inf_peri <- componente_peri("ob_neo", unis, tri, modo) + componente_peri("ob_pos", unis, tri, modo)
      inf <- somar_trienio(ifelse(is.na(inf_peri), inf_ob, inf_peri), anos)
      nv <- somar_trienio(componente("nados", unis, tri, modo, "HM"), anos)
      ic <- ic_poisson(inf, conf)
      num <- inf; den <- nv
      li <- razao(ic$li, nv, 1000); ls <- razao(ic$ls, nv, 1000)
      pares(3L)
      razao(inf, nv, 1000)
    },
    preterm = , baixo_peso = {
      tri <- seq.int(min(anos) - 2L, max(anos))
      med <- if (id == "preterm") c("nv_pre", "nv_gest") else c("nv_bp", "nv_peso")
      num <- somar_trienio(componente_peri(med[1], unis, tri, modo), anos)
      den <- somar_trienio(componente_peri(med[2], unis, tri, modo), anos)
      ic <- ic_binomial(num, den, conf); li <- ic$li; ls <- ic$ls
      pares(3L)
      razao(num, den, 100)
    },
    mi_neo = , mi_neop = , mi_pos = , mf_tardia = , m_perinatal = {
      # Triénio terminado no ano. Os fetos mortos tardios são os óbitos
      # perinatais menos os neonatais precoces; nas taxas fetal e perinatal o
      # denominador são os nascimentos (nados-vivos + fetos mortos tardios).
      tri <- seq.int(min(anos) - 2L, max(anos))
      t3 <- function(med) somar_trienio(componente_peri(med, unis, tri, modo), anos)
      nv <- somar_trienio(componente("nados", unis, tri, modo, "HM"), anos)
      fetos <- function() t3("ob_peri") - t3("ob_neop")
      num <- switch(id, mi_neo = t3("ob_neo"), mi_neop = t3("ob_neop"), mi_pos = t3("ob_pos"),
                    mf_tardia = fetos(), m_perinatal = t3("ob_peri"))
      den <- if (id %in% c("mf_tardia", "m_perinatal")) nv + fetos() else nv
      ic <- ic_poisson(num, conf)
      li <- razao(ic$li, den, 1000); ls <- razao(ic$ls, den, 1000)
      pares(3L)
      razao(num, den, 1000)
    },
    farmacias = , camas = {
      # Por 10 000 (farmácias) ou 1000 (camas) habitantes, população média.
      num <- componente_recurso(id, unis, ext, modo); den <- media("pop_total", "HM"); usa_media <- TRUE
      razao(num, den, if (id == "farmacias") 10000 else 1000)
    },
    agua_segura = {
      num <- componente_recurso("agua_x", unis, ext, modo); den <- componente_recurso("agua_pop", unis, ext, modo)
      v <- razao(num, den, 1)
      num <- den <- NULL
      v
    },
    rsi = , pens = , pens_media = , poder_compra = , ganho = , emp_sector = , residuos = , residuos_sel = ,
    escolaridade = , analfab = {
      r <- calcular_ctx(id, unis, anos, modo, causa %||% causa_padrao(id), ext, media, comp)
      num <- r$num; den <- r$den; marcas <- r$marca
      m <- r$motivo[, as.character(anos), drop = FALSE]
      motivo[nzchar(m)] <- m[nzchar(m)]
      usa_media <- id %in% IND_MEDIA_POP
      pares()
      razao(num, den, r$mult)
    },
    nasc_menor20 = , nasc_35mais = {
      # Triénio terminado no ano, sobre os nados-vivos com idade da mãe conhecida.
      tri <- seq.int(min(anos) - 2L, max(anos))
      g <- function(k) componente(paste0("nados_m_", k), unis, tri, modo, "HM")
      todos <- Reduce(`+`, lapply(seq(15L, 45L, by = 5L), g))
      sel <- if (id == "nasc_menor20") g(15L) else g(35L) + g(40L) + g(45L)
      num <- somar_trienio(sel, anos); den <- somar_trienio(todos, anos)
      ic <- ic_binomial(num, den, conf); li <- ic$li; ls <- ic$ls
      pares(3L)
      razao(num, den, 100)
    },
    pop_censo = componente("censo_pop", unis, sort(unique(c(anos, anos - 10L))), modo)[, as.character(anos), drop = FALSE],
    var_censo = {
      m <- componente("censo_pop", unis, sort(unique(c(anos, anos - 10L))), modo)
      agora <- m[, as.character(anos), drop = FALSE]
      antes <- m[, as.character(anos - 10L), drop = FALSE]
      colnames(antes) <- colnames(agora)
      num <- agora - antes; den <- antes
      razao(num, den, 100)
    },
    desemp = {
      # Média anual dos inscritos no fim de cada mês / população média com 15 e
      # mais anos. Só o Continente: sem valor nas unidades com municípios das ilhas.
      num <- comp("desemp"); den <- media("pop_total") - media("pop_0_14"); usa_media <- TRUE
      ilhas <- substr(geo_mun()$dico, 1, 2) > "18" # distritos 01-18 no Continente
      fora <- as.vector((pesos_matriz(unis, "total", NA_integer_, modo_inteiro(modo)) > 0) %*% ilhas) > 0
      motivo[fora, ] <- RAZAO_SO_CONTINENTE
      razao(num, den, 1000)
    },
    stop("Indicador sem cálculo: ", id, call. = FALSE)
  )
  manter <- as.character(anos)
  pega <- function(m) if (is.null(m)) NA_real_ else as.vector(m[, manter, drop = FALSE])
  if (any(nzchar(motivo))) {
    for (m in c("val", "li", "ls")) {
      x <- get(m)
      if (!is.null(x)) { x[, manter][nzchar(motivo)] <- NA_real_; assign(m, x) }
    }
  }
  out <- data.frame(
    uni = rep(unis, times = length(anos)),
    ano = rep(anos, each = length(unis)),
    valor = pega(val), li = pega(li), ls = pega(ls), num = pega(num), den = pega(den), marca = "",
    stringsAsFactors = FALSE
  )
  if (!is.null(marcas)) out$marca <- ifelse(is.finite(out$valor), as.vector(marcas[, manter, drop = FALSE]), "")
  if (usa_media && base2020 == "quebra") motivo[, as.character(intersect(anos, ANO_QUEBRA_POP))] <- RAZAO_QUEBRA_POP
  if (any(nzchar(motivo))) out$razao <- as.vector(motivo)
  out[order(match(out$uni, unis), out$ano), , drop = FALSE]
}

# Pirâmide etária: população por sexo e grupo quinquenal.
piramide <- function(unis, anos, modo = "inteiro") {
  x <- agregar("pop", unis, anos, modo, function(d) base_banda(d$idade), por = c("sexo", "idade"))
  x$pct <- stats::ave(x$v, x$uni, x$ano, FUN = function(v) v / sum(v, na.rm = TRUE) * 100)
  x
}

# Significância face a uma referência: o intervalo da unidade não contém o
# valor da referência.
SINAIS <- c(sup = "▲", inf = "▼", sem = "=")

significancia <- function(li, ls, ref) {
  ifelse(!is.finite(li) | !is.finite(ls) | !is.finite(ref), NA_character_,
         ifelse(li > ref, "sup", ifelse(ls < ref, "inf", "sem")))
}

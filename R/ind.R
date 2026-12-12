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
  ifelse(idade < 15, "0", ifelse(idade >= 75, "75", as.character(idade %/% 5 * 5)))
}

# Um componente, como matriz unidades x anos.
componente <- function(nome, unis, anos, modo = "inteiro", sexo = "HM") {
  fs <- filtro_sexo(sexo)
  pop <- function(f, base) agregar("pop", unis, anos, modo, base, e_filtros(fs, f))
  x <- switch(
    nome,
    pop_total = pop(NULL, "total"),
    pop_0_14 = pop(function(d) d$idade < 15, "0"),
    pop_15_64 = pop(function(d) d$idade >= 15 & d$idade < 65, "15_64"),
    pop_65_mais = pop(function(d) d$idade >= 65, "65_plus"),
    pop_75_mais = pop(function(d) d$idade >= 75, "75"),
    nados = agregar("nasc", unis, anos, modo, "nasc", function(d) is.na(d$idade)),
    censo_pop = agregar("censo", unis, anos, modo, "total", function(d) is.na(d$idade)),
    {
      if (grepl("^pop_f_[0-9]+$", nome)) {
        g <- as.integer(sub("^pop_f_", "", nome))
        agregar("pop", unis, anos, modo, paste0("f", g), function(d) d$sexo == "M" & d$idade == g)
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
  li <- ls <- rep(NA_real_, length(x))
  li[ok] <- ifelse(x[ok] == 0, 0, stats::qbeta(a / 2, pmax(x[ok], 1e-12), n[ok] - x[ok] + 1))
  ls[ok] <- ifelse(x[ok] == n[ok], 1, stats::qbeta(1 - a / 2, x[ok] + 1, pmax(n[ok] - x[ok], 1e-12)))
  list(li = li * 100, ls = ls * 100)
}

razao <- function(num, den, mult) ifelse(is.finite(num) & is.finite(den) & den > 0, num / den * mult, NA_real_)

# População média do ano: média das estimativas a 31/12 do ano anterior e do
# próprio, como o INE nas taxas brutas. O primeiro ano da série usa a sua.
media_anual <- function(m) {
  antes <- cbind(NA_real_, m[, -ncol(m), drop = FALSE])
  out <- ifelse(is.finite(antes), (m + antes) / 2, m)
  dimnames(out) <- dimnames(m)
  out
}

# ---------------------------------------------------------------- indicadores
# Devolve data.frame(uni, ano, valor, li, ls, num, den).
calcular <- function(id, unis, anos, modo = "inteiro", sexo = "HM", conf = 0.95) {
  anos <- sort(unique(as.integer(anos)))
  if (id %in% c("ev", "ev65")) return(calcular_ev(unis, anos, modo, sexo, if (id == "ev65") 65L else 0L, conf))
  ext <- c(min(anos) - 1L, anos) # o ano anterior, para a população média
  comp <- function(nome, s = sexo) componente(nome, unis, ext, modo, s)
  num <- den <- li <- ls <- NULL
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
      num <- comp("nados", "HM"); den <- media_anual(comp("pop_total", "HM"))
      ic <- ic_poisson(num, conf)
      li <- razao(ic$li, den, 1000); ls <- razao(ic$ls, den, 1000)
      razao(num, den, 1000)
    },
    isf = {
      # Soma das taxas de fecundidade dos sete grupos quinquenais 15-49, vezes
      # cinco; mulheres a meio do ano. Reproduz o índice publicado pelo INE.
      taxas <- lapply(seq(15L, 45L, by = 5L), function(g) {
        razao(comp(paste0("nados_m_", g), "HM"), media_anual(comp(paste0("pop_f_", g), "HM")), 1)
      })
      Reduce(`+`, taxas) * 5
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
    stop("Indicador sem cálculo: ", id, call. = FALSE)
  )
  manter <- as.character(anos)
  pega <- function(m) if (is.null(m)) NA_real_ else as.vector(m[, manter, drop = FALSE])
  out <- data.frame(
    uni = rep(unis, times = length(anos)),
    ano = rep(anos, each = length(unis)),
    valor = pega(val), li = pega(li), ls = pega(ls), num = pega(num), den = pega(den), marca = "",
    stringsAsFactors = FALSE
  )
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

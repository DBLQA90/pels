# Contexto socioeconómico (capítulo B): componentes aditivos do INE em
# contexto.parquet (ver pipe/contexto.R). Cada indicador é uma razão de somas
# sobre os municípios da unidade; nunca uma média de taxas municipais.

IND_CONTEXTO <- c("rsi", "pens", "pens_media", "poder_compra", "ganho", "emp_sector", "residuos", "residuos_sel",
                  "escolaridade", "analfab")

# Medidas que o INE publica para todos os municípios: sem linha, o município
# não foi publicado (não é zero), e a unidade que o contém fica sem valor.
MEDIDAS_COMPLETAS <- c(pens = "pens", pens_media = "pens", poder_compra = "pc_quota", ganho = "ganho_valor",
                       emp_sector = "emp_total", residuos = "res_total", residuos_sel = "res_total")
RAZAO_INCOMPLETO <- "o INE não publicou o valor de um dos municípios da unidade"

# Escolhas dentro do indicador (como as causas): setor e nível de escolaridade.
SETORES <- c("Setor primário" = "emp_prim", "Setor secundário" = "emp_sec", "Setor terciário" = "emp_ter")
NIVEIS_ESC <- c("Sem nível de escolaridade completo" = "nenhum", "Ensino básico" = "esc_basico",
                "Ensino secundário e pós-secundário" = "esc_secund", "Ensino superior" = "esc_super")

# Partes ocultadas (segredo estatístico) que, estimadas, marcam o valor (≈)
# quando pesam mais do que isto no denominador.
PARTE_ESTIMADA <- 0.01

componente_ctx <- function(medida, unis, anos, modo = "inteiro") {
  x <- agregar("contexto", unis, anos, modo, "total", function(d) d$medida == medida, valor = "valor")
  matriz_uni_ano(x, unis, anos) # NA nos anos sem a medida
}

# TRUE onde todos os municípios da unidade têm a medida publicada. Um município
# criado em 1998 sem valor, com o de origem publicado (o INE juntou-os, como os
# resíduos de Odivelas em Loures), só estraga as unidades com um dos dois.
completo_ctx <- function(medida, unis, anos, modo = "inteiro") {
  d <- dados("contexto")
  d <- d[d$medida == medida, , drop = FALSE]
  mun <- geo_mun()$dico
  out <- matrix(TRUE, length(unis), length(anos), dimnames = list(unis, as.character(anos)))
  for (k in seq_along(anos)) {
    pub <- d$geo[d$ano == anos[k]]
    if (length(pub) == 0) next
    w <- pesos_matriz(unis, "total", anos[k], modo) > 0
    falta <- !mun %in% pub
    ok <- as.vector(w %*% falta) == 0
    for (par in EV_PARES) {
      i <- match(par, mun)
      if (falta[i[2]] && !falta[i[1]]) {
        # O novo município está no de origem: bem nas unidades com os dois.
        ambos <- w[, i[1]] & w[, i[2]]
        resto <- falta; resto[i[2]] <- FALSE
        ok[ambos] <- as.vector(w[ambos, , drop = FALSE] %*% resto) == 0
        ok[xor(w[, i[1]], w[, i[2]])] <- FALSE
      }
    }
    # Portugal e o Continente usam a linha publicada pelo INE, se existir.
    for (u in intersect(unis, c("pt", "pt1"))) if (u %in% pub) ok[match(u, unis)] <- TRUE
    out[, k] <- ok
  }
  out
}

# Devolve list(val, num, den, marca, motivo) com matrizes unidades x anos.
calcular_ctx <- function(id, unis, anos, modo, causa, ext, media, comp) {
  ctx <- function(m) componente_ctx(m, unis, ext, modo)
  marca <- matrix("", length(unis), length(ext), dimnames = list(unis, as.character(ext)))
  r <- switch(
    id,
    rsi = list(num = ctx("rsi"), den = media("pop_total", "HM") - media("pop_0_14", "HM"), mult = 1000),
    pens = list(num = ctx("pens"), den = comp("pop_total", "HM") - comp("pop_0_14", "HM"), mult = 1000),
    pens_media = list(num = ctx("pens_valor"), den = ctx("pens"), mult = 1),
    poder_compra = list(num = ctx("pc_quota"), den = ctx("pc_peso"), mult = 100),
    residuos = list(num = ctx("res_total"), den = media("pop_total", "HM"), mult = 1000),
    residuos_sel = list(num = ctx("res_sel"), den = media("pop_total", "HM"), mult = 1000),
    ganho = {
      den <- ctx("emp_total")
      rec <- ctx("ganho_rec") + ctx("emp_rec")
      marca[is.finite(rec) & rec > 0] <- "≈"
      list(num = ctx("ganho_valor"), den = den, mult = 1)
    },
    emp_sector = {
      den <- ctx("emp_total")
      est <- ctx("emp_estim")
      marca[is.finite(est) & is.finite(den) & est > PARTE_ESTIMADA * den] <- "≈"
      list(num = ctx(causa), den = den, mult = 100)
    },
    escolaridade = {
      den <- componente("censo_pop", unis, ext, modo)
      num <- if (causa == "nenhum") den - ctx("esc_total") else ctx(causa)
      list(num = num, den = den, mult = 100)
    },
    analfab = list(num = ctx("analf"), den = componente("censo_10_mais", unis, ext, modo), mult = 100)
  )
  motivo <- matrix("", length(unis), length(ext), dimnames = list(unis, as.character(ext)))
  if (id %in% names(MEDIDAS_COMPLETAS)) motivo[!completo_ctx(MEDIDAS_COMPLETAS[[id]], unis, ext, modo)] <- RAZAO_INCOMPLETO
  if (id == "pens_media") motivo[!completo_ctx("pens_valor", unis, ext, modo) & !nzchar(motivo)] <- RAZAO_INCOMPLETO
  r$marca <- marca
  r$motivo <- motivo
  r
}

# O nível de escolaridade e o setor escolhem-se como as causas.
escolhas_ctx <- function(id) switch(id, emp_sector = SETORES, escolaridade = NIVEIS_ESC, NULL)

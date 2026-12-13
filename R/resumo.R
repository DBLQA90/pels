# Resumo do perfil: o quadro resumo e os aspetos a destacar. Para cada indicador
# comparável (sem dimensão: taxas, proporções, índices), o último ano com valor
# do local, o valor dos comparadores e da referência, e a distribuição das 39
# ULS do Continente (mínimo, quartis, máximo), como os "spine charts" do
# Fingertips (OHID, Inglaterra). Os destaques saem do quadro: diferenças
# significativas face à referência, no sentido da polaridade do indicador.

# Fora do quadro: distribuições (cada escolha é uma parte de um todo, sem uma
# que as resuma).
IND_FORA_RESUMO <- c("mort_prop", "mort_prop75", "emp_sector")
# A escolha que representa o indicador no quadro, quando não é a primeira.
RESUMO_ESCOLHA <- c(escolaridade = "esc_super")

ind_resumo <- function() {
  # Pela ordem das páginas: capítulo, secção, indicador.
  x <- do.call(rbind, lapply(capitulos()$cap, ind_do_cap))
  x[x$estado == "pronto" & x$adim == 1 & x$graf != "piramide" & !x$id %in% IND_FORA_RESUMO, , drop = FALSE]
}

uls_continente <- function() geo_uni()$id[geo_uni()$tipo %in% c("uls", "ulsp")]

ESTADOS_RESUMO <- c(melhor = "Melhor", pior = "Pior", semelhante = "Sem diferença significativa",
                    acima = "Acima", abaixo = "Abaixo", nao = "Sem comparação")

# O estado do local face à referência: com polaridade, melhor ou pior; numa
# polaridade neutra, acima ou abaixo; sem intervalo ou referência, "nao".
estado_resumo <- function(sinal, polaridade) {
  polaridade <- rep_len(polaridade, length(sinal))
  ifelse(is.na(sinal), "nao",
         ifelse(sinal == "sem", "semelhante",
                ifelse(polaridade == "neutra", ifelse(sinal == "sup", "acima", "abaixo"),
                       ifelse((sinal == "sup") == (polaridade == "maior_melhor"), "melhor", "pior"))))
}

# Uma linha do quadro. NULL se o indicador não tem valor para o local.
linha_resumo <- function(id, e) {
  info <- ind_info(id)
  escolha <- if (id %in% names(RESUMO_ESCOLHA)) RESUMO_ESCOLHA[[id]] else causa_padrao(id)
  calc <- function(unis, anos) {
    calcular(id, unis, anos, e$modo, "HM", conf = e$conf, base2020 = e$base2020 %||% BASE_2020_PADRAO, causa = escolha)
  }
  # O último ano com valor do local; depois, os outros só nesse ano.
  p <- calc(e$principal, e$anos)
  p <- p[is.finite(p$valor), , drop = FALSE]
  if (nrow(p) == 0) return(NULL)
  ano <- max(p$ano)
  uls <- uls_continente()
  outros <- setdiff(unique(c(e$comparadores, if (!is.na(e$referencia)) e$referencia, uls)), e$principal)
  x <- rbind(p[p$ano == ano, intersect(names(p), c("uni", "ano", "valor", "li", "ls", "marca"))],
             calc(outros, ano)[, intersect(names(p), c("uni", "ano", "valor", "li", "ls", "marca"))])
  val <- function(u) x$valor[match(u, x$uni)]
  loc <- x[1, ]
  ref <- if (!is.na(e$referencia)) val(e$referencia) else NA_real_
  sinal <- if (is.finite(ref) && is.finite(loc$li) && e$referencia != e$principal) significancia(loc$li, loc$ls, ref) else NA_character_
  v_uls <- val(uls)
  ok <- is.finite(v_uls)
  q <- if (sum(ok) >= 5) stats::quantile(v_uls[ok], c(0, 0.25, 0.5, 0.75, 1), names = FALSE) else rep(NA_real_, 5)
  # A melhor e a pior ULS (com polaridade neutra: a de valor mais baixo e mais alto).
  baixa <- if (any(ok)) uls[ok][which.min(v_uls[ok])] else NA_character_
  alta <- if (any(ok)) uls[ok][which.max(v_uls[ok])] else NA_character_
  data.frame(
    id = id, cap = info$cap, sec = info$sec, nome = info$nome, unidade = info$unidade, casas = as.integer(info$casas),
    polaridade = info$polaridade, escolha = rotulo_causa(id, escolha) %||% NA_character_,
    ano = ano, periodo = rotulo_ano(ano, as.integer(info$janela)),
    valor = loc$valor, li = loc$li %||% NA_real_, ls = loc$ls %||% NA_real_, marca = loc$marca %||% "",
    ref = ref, sinal = sinal, estado = estado_resumo(sinal, info$polaridade),
    comp = I(list(stats::setNames(val(e$comparadores), e$comparadores))),
    uls_min = q[1], uls_q1 = q[2], uls_med = q[3], uls_q3 = q[4], uls_max = q[5], uls_n = sum(ok),
    uls_baixa = baixa, uls_alta = alta,
    stringsAsFactors = FALSE
  )
}

# O quadro inteiro. Um indicador que falhe (dados em falta) fica de fora, com
# aviso, em vez de levar o quadro com ele.
quadro_resumo <- function(e, ids = ind_resumo()$id) {
  ids <- c(intersect(ind_resumo()$id, ids), setdiff(ids, ind_resumo()$id))
  linhas <- lapply(ids, function(id) {
    tryCatch(linha_resumo(id, e), error = function(err) {
      warning("Quadro resumo, ", id, ": ", conditionMessage(err), call. = FALSE)
      NULL
    })
  })
  linhas <- linhas[!vapply(linhas, is.null, logical(1))]
  if (length(linhas) == 0) return(NULL)
  out <- do.call(rbind, linhas)
  rownames(out) <- NULL
  out
}

# Aspetos a destacar: as diferenças significativas face à referência, das
# maiores (em proporção da referência) para as menores.
destaques <- function(q, n = 8L) {
  if (is.null(q)) return(NULL)
  q <- q[q$estado %in% c("melhor", "pior", "acima", "abaixo"), , drop = FALSE]
  if (nrow(q) == 0) return(q)
  q$dif <- (q$valor - q$ref) / abs(q$ref)
  q <- q[order(-abs(q$dif)), , drop = FALSE]
  do.call(rbind, lapply(split(q, factor(q$estado, levels = c("pior", "melhor", "acima", "abaixo"))), utils::head, n))
}

# A frase de um destaque.
frase_destaque <- function(l, nome_ref) {
  nome <- l$nome
  if (!is.na(l$escolha)) nome <- paste0(nome, " (", tolower(l$escolha), ")")
  un <- if (l$unidade %in% c("%", "‰")) l$unidade else paste0(" ", l$unidade)
  pct <- formatar(abs(l$dif) * 100, 0)
  sentido <- if (l$valor > l$ref) "acima" else "abaixo"
  paste0(nome, ", ", l$periodo, ": ", formatar(l$valor, l$casas), un, ", ", pct, "% ", sentido, " de ", nome_ref,
         " (", formatar(l$ref, l$casas), un, ").")
}

# ------------------------------------------------------------------ ecrã
# Cores de estado (só com sinal e palavra ao lado, nunca sozinhas).
COR_ESTADO <- c(melhor = "#0aac23", pior = "#dc3c3d", semelhante = "#8c8c8c", acima = "#257de0", abaixo = "#257de0",
                nao = "#ffffff")
CURTO_ESTADO <- c(melhor = "melhor", pior = "pior", semelhante = "semelhante", acima = "acima", abaixo = "abaixo", nao = "")
SINAL_ESTADO <- c(melhor = "●", pior = "●", semelhante = "○", acima = "▲", abaixo = "▼", nao = "")

# Spine chart de uma linha: as ULS do mínimo ao máximo (cinzento claro), os
# 50% do meio (cinzento), a referência (traço) e o local (círculo). Com
# polaridade, o pior fica à esquerda e o melhor à direita.
# Geometria do spine chart, em píxeis, comum ao SVG (ecrã, PDF) e ao PNG (Word).
spine_geom <- function(l, largura, altura) {
  if (!is.finite(l$uls_min) || !is.finite(l$valor)) return(NULL)
  dom <- range(c(l$uls_min, l$uls_max, l$valor, l$ref), na.rm = TRUE)
  if (diff(dom) == 0) dom <- dom + c(-1, 1)
  m <- 8
  inv <- l$polaridade == "menor_melhor"
  px <- function(v) {
    f <- (v - dom[1]) / diff(dom)
    if (inv) f <- 1 - f
    m + f * (largura - 2 * m)
  }
  ret <- function(a, b, h, cor) {
    x <- sort(c(px(a), px(b)))
    data.frame(x = x[1], y = (altura - h) / 2, w = max(x[2] - x[1], 1), h = h, cor = cor)
  }
  list(
    faixas = rbind(ret(l$uls_min, l$uls_max, 10, "#e7e7e7"), ret(l$uls_q1, l$uls_q3, 10, "#c2c2c2")),
    ref = if (is.finite(l$ref)) px(l$ref) else NA_real_,
    ponto = list(x = px(l$valor), y = altura / 2, r = 5.5, cor = COR_ESTADO[[l$estado]],
                 borda = if (l$estado == "nao") "#0b0b0b" else "#ffffff", lwd = if (l$estado == "nao") 1.5 else 2)
  )
}

spine_titulo <- function(l, nome_ref = NULL) {
  fmt <- function(v) formatar(v, l$casas)
  paste0("ULS: ", fmt(l$uls_min), " (", nome_uni(l$uls_baixa), ") a ", fmt(l$uls_max), " (", nome_uni(l$uls_alta),
         "); metade do meio entre ", fmt(l$uls_q1), " e ", fmt(l$uls_q3), ". Local: ", fmt(l$valor),
         if (is.finite(l$ref) && !is.null(nome_ref)) paste0(". ", nome_ref, ": ", fmt(l$ref)) else "")
}

spine_svg <- function(l, nome_ref = NULL, largura = 220, altura = 24) {
  g <- spine_geom(l, largura, altura)
  if (is.null(g)) return("")
  titulo <- spine_titulo(l, nome_ref)
  f <- g$faixas
  partes <- c(
    sprintf('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="2" fill="%s"/>', f$x, f$y, f$w, f$h, f$cor),
    if (is.finite(g$ref)) sprintf('<rect x="%.1f" y="2" width="2" height="%d" fill="#0b0b0b"/>', g$ref - 1, altura - 4),
    sprintf('<circle cx="%.1f" cy="%.1f" r="%s" fill="%s" stroke="%s" stroke-width="%s"/>', g$ponto$x, g$ponto$y, g$ponto$r,
            g$ponto$cor, g$ponto$borda, g$ponto$lwd)
  )
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d" role="img" aria-label="%s"><title>%s</title>%s</svg>', largura, altura,
          htmltools::htmlEscape(titulo, TRUE), htmltools::htmlEscape(titulo), paste(partes, collapse = ""))
}

# O mesmo em PNG (o Word não mostra SVG em todas as versões), a `escala` vezes
# a resolução em píxeis.
spine_png <- function(l, ficheiro, largura = 160, altura = 20, escala = 4) {
  g <- spine_geom(l, largura, altura)
  if (is.null(g)) return(FALSE)
  ragg::agg_png(ficheiro, width = largura * escala, height = altura * escala, res = 72 * escala, background = "white")
  on.exit(grDevices::dev.off())
  vp <- grid::viewport(xscale = c(0, largura), yscale = c(altura, 0))
  grid::pushViewport(vp)
  f <- g$faixas
  for (i in seq_len(nrow(f))) {
    grid::grid.roundrect(grid::unit(f$x[i], "native"), grid::unit(f$y[i], "native"), grid::unit(f$w[i], "native"), grid::unit(f$h[i], "native"),
                         r = grid::unit(2, "bigpts"), just = c("left", "bottom"),
                         gp = grid::gpar(fill = f$cor[i], col = NA))
  }
  if (is.finite(g$ref)) grid::grid.rect(grid::unit(g$ref - 1, "native"), grid::unit(2, "native"), grid::unit(2, "native"),
                                        grid::unit(altura - 4, "native"), just = c("left", "bottom"), gp = grid::gpar(fill = "#0b0b0b", col = NA))
  p <- g$ponto
  grid::grid.circle(grid::unit(p$x, "native"), grid::unit(p$y, "native"), r = grid::unit(p$r, "bigpts"),
                    gp = grid::gpar(fill = p$cor, col = p$borda, lwd = p$lwd))
  TRUE
}

# formatar() com casas decimais por elemento.
formatar_v <- function(x, casas) unname(mapply(formatar, x, casas))

tabela_resumo <- function(q, e) {
  caps <- capitulos()
  un <- function(u) ifelse(u %in% c("%", "‰"), u, paste0(" ", u))
  nome_ref <- if (!is.na(e$referencia)) nome_uni(e$referencia)
  t <- data.frame(
    `Capítulo` = caps$nome[match(q$cap, caps$cap)],
    # O nome leva ao bloco do indicador no seu capítulo.
    Indicador = paste0("<a href='#' title='Abrir o indicador' onclick=\"", ir_js(q$cap, id_bloco(q$id)), "\">",
                       htmltools::htmlEscape(q$nome), "</a>",
                       ifelse(is.na(q$escolha), "", paste0(" <span class='text-muted'>(", htmltools::htmlEscape(tolower(q$escolha)), ")</span>")),
                       "<br><small class='text-muted'>", htmltools::htmlEscape(q$unidade), "</small>"),
    `Período` = q$periodo,
    Local = paste0(formatar_v(q$valor, q$casas), q$marca, " <span style='color:", ifelse(q$estado == "nao", "inherit", COR_ESTADO[q$estado]),
                   "' title='", ESTADOS_RESUMO[q$estado], "'>", SINAL_ESTADO[q$estado], "</span>",
                   ifelse(q$estado == "nao", "", paste0("<br><small class='text-muted'>", CURTO_ESTADO[q$estado], "</small>"))),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  for (u in e$comparadores) {
    v <- vapply(q$comp, function(z) if (u %in% names(z)) z[[u]] else NA_real_, numeric(1))
    t[[nome_uni(u)]] <- ifelse(is.finite(v), formatar_v(v, q$casas), "—")
  }
  t$ULS <- vapply(seq_len(nrow(q)), function(i) spine_svg(q[i, ], nome_ref), character(1))
  cols <- list(
    `Capítulo` = reactable::colDef(show = FALSE),
    Indicador = reactable::colDef(html = TRUE, minWidth = 260),
    `Período` = reactable::colDef(minWidth = 90),
    Local = reactable::colDef(html = TRUE, align = "right", minWidth = 110,
                              header = paste0(nome_uni(e$principal))),
    ULS = reactable::colDef(html = TRUE, minWidth = 240, sortable = FALSE,
                            header = "ULS do Continente: pior ← → melhor")
  )
  for (u in e$comparadores) {
    cols[[nome_uni(u)]] <- reactable::colDef(align = "right", minWidth = 100,
                                             header = if (identical(u, e$referencia)) paste0(nome_uni(u), " (ref.)") else nome_uni(u))
  }
  # Uma tabela por capítulo, com o título por cima (as colunas iguais em todas).
  shiny::tagList(lapply(unique(t$`Capítulo`), function(k) {
    i <- t$`Capítulo` == k
    shiny::tagList(
      shiny::tags$h5(class = "mt-4 mb-1", k, shiny::tags$small(class = "text-muted ms-2", caps$pergunta[match(k, caps$nome)])),
      reactable::reactable(t[i, , drop = FALSE], compact = TRUE, pagination = FALSE, sortable = FALSE, columns = cols,
                           rowStyle = list(verticalAlign = "middle"))
    )
  }))
}

legenda_resumo <- function(e) {
  ponto <- function(estado, rotulo = ESTADOS_RESUMO[[estado]]) {
    shiny::tags$span(class = "me-3", shiny::HTML(sprintf(
      '<svg width="14" height="14"><circle cx="7" cy="7" r="5.5" fill="%s" stroke="%s" stroke-width="%s"/></svg>',
      COR_ESTADO[[estado]], if (estado == "nao") "#0b0b0b" else "#ffffff", if (estado == "nao") 1.5 else 2)),
      " ", rotulo)
  }
  ref <- if (!is.na(e$referencia)) nome_uni(e$referencia) else NULL
  shiny::tags$div(
    class = "small text-muted mb-2",
    shiny::tags$div(
      if (is.null(ref)) "Sem referência escolhida: os valores não são comparados." else
        paste0("Face a ", ref, " (a referência, traço preto no gráfico), com intervalo de confiança de ",
               formatC(e$conf * 100, format = "fg"), "%:")),
    if (!is.null(ref)) shiny::tags$div(ponto("melhor"), ponto("pior"), ponto("semelhante"),
                                                    ponto("acima", "Acima ou abaixo (polaridade neutra)"), ponto("nao")),
    shiny::tags$div("No gráfico: as 39 ULS do Continente, do mínimo ao máximo (cinzento claro) e a metade do meio (cinzento escuro); ",
                    "nos indicadores com polaridade, o pior à esquerda. Passe o rato para ver os valores. ",
                    "Com polaridade neutra, acima e abaixo não são melhor nem pior. Sem intervalo de confiança (dados administrativos, ",
                    "Censos), não há comparação estatística.")
  )
}

destaques_ui <- function(q, e) {
  if (is.na(e$referencia)) return(shiny::tags$p(class = "text-muted", "Escolha uma referência na barra do lado esquerdo (Comparadores) para ver os aspetos a destacar."))
  if (is.null(q)) return(shiny::tags$p(class = "text-muted", "Sem valores para o local escolhido."))
  d <- destaques(q)
  ref <- nome_uni(e$referencia)
  lista <- function(estado, titulo) {
    x <- d[d$estado %in% estado, , drop = FALSE]
    bslib::card(
      fill = FALSE,
      bslib::card_header(shiny::HTML(paste0("<span style='color:", COR_ESTADO[[estado[1]]], "'>", SINAL_ESTADO[[estado[1]]], "</span> ", titulo))),
      bslib::card_body(
        if (nrow(x) == 0) shiny::tags$p(class = "text-muted", "Nenhum.") else
          shiny::tags$ul(class = "mb-0", lapply(seq_len(nrow(x)), function(i) shiny::tags$li(frase_destaque(x[i, ], ref))))
      )
    )
  }
  shiny::tagList(
    bslib::layout_column_wrap(width = "380px", fill = FALSE, heights_equal = "row",
                              lista("pior", paste("Pior do que", ref)),
                              lista("melhor", paste("Melhor do que", ref)),
                              lista(c("acima", "abaixo"), "Outras diferenças significativas (sem polaridade)")),
    shiny::tags$p(class = "small text-muted mt-2",
                  "Diferenças estatisticamente significativas no último período com valor, ordenadas pela diferença relativa; até oito em cada grupo.")
  )
}

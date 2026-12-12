# Mapas: só para indicadores adimensionais (taxas, proporções, índices), em que
# comparar unidades de tamanhos diferentes faz sentido.
#
# Níveis: os municípios da unidade principal, todos os municípios, as ULS, as
# NUTS III ou as NUTS II. A unidade principal fica contornada a escuro. Escala
# sequencial de um só tom (claro = baixo, escuro = alto), com a legenda em
# valores do indicador.

NIVEIS_MAPA <- c("Municípios da unidade" = "dentro", "Todos os municípios" = "mun", "ULS" = "uls",
                 "NUTS III" = "n3", "NUTS II" = "n2")

SEQ_CLARO <- "#e3eefb"
SEQ_ESCURO <- "#0d3a75"
DIV_NEG <- "#b5461b"
DIV_MEIO <- "#ededed"

mapa_poligonos <- function(nivel) {
  em_cache(paste0("mapa:", nivel), function() {
    as.data.frame(nanoparquet::read_parquet(pasta_inst("geo", paste0("mapa_", nivel, ".parquet"))))
  })
}

mapa_caixas <- function() em_cache("mapa:caixas", function() as.data.frame(nanoparquet::read_parquet(pasta_inst("geo", "mapa_caixas.parquet"))))

# As unidades a mostrar e o ficheiro de polígonos de um nível.
unidades_mapa <- function(nivel, principal, versao = "24") {
  if (nivel == "dentro") {
    p <- geo_pert()
    membros <- p$dico[p$uni == principal]
    if (length(membros) <= 1) {
      # Um município: os da sua NUTS III.
      m <- geo_mun()
      n3 <- m[[paste0("n3_", versao)]][m$dico %in% membros]
      membros <- m$dico[m[[paste0("n3_", versao)]] %in% n3]
    }
    return(list(ficheiro = "mun", unis = paste0("m", membros)))
  }
  if (nivel == "mun") return(list(ficheiro = "mun", unis = paste0("m", geo_mun()$dico)))
  if (nivel == "uls") return(list(ficheiro = "uls", unis = geo_uni()$id[geo_uni()$tipo %in% c("uls", "ulsp")]))
  tipo <- paste0(nivel, "_", versao)
  list(ficheiro = tipo, unis = geo_uni()$id[geo_uni()$tipo == tipo])
}

# Contorno da unidade principal: os seus polígonos, no primeiro ficheiro de
# mapa que a tem (as coordenadas são as mesmas em todos). Sem ficheiro próprio
# (região-plano, região de saúde, grupo de ULS), contornam-se os seus
# municípios; para o país inteiro não há contorno.
FICHEIROS_MAPA <- c("mun", "uls", "n3_24", "n2_24", "n3_13", "n2_13")

contorno_principal <- function(principal) {
  for (f in FICHEIROS_MAPA) {
    pol <- mapa_poligonos(f)
    if (principal %in% pol$id) return(pol[pol$id == principal, , drop = FALSE])
  }
  p <- geo_pert()
  membros <- paste0("m", p$dico[p$uni == principal])
  if (length(membros) == 0 || length(membros) > 60) return(NULL)
  pol <- mapa_poligonos("mun")
  pol[pol$id %in% membros, , drop = FALSE]
}

fig_mapa <- function(valores, info, nivel_ficheiro, principal, ano, titulo = TRUE, subtitulo = NULL) {
  pol <- mapa_poligonos(nivel_ficheiro)
  pol <- pol[pol$id %in% valores$uni, , drop = FALSE]
  pol$valor <- valores$valor[match(pol$id, valores$uni)]
  pol$tip <- paste0(nome_uni(pol$id), "\n", rotulo_ano(ano, info$janela), ": ",
                    ifelse(is.finite(pol$valor), paste(formatar(pol$valor, info$casas), info$unidade), "sem valor"))
  pol$grupo <- paste(pol$id, pol$parte)
  caixas <- mapa_caixas()
  # Só as caixas das ilhas que têm polígonos no mapa.
  dentro <- vapply(split(caixas, caixas$caixa), function(c) {
    any(pol$x >= min(c$x) & pol$x <= max(c$x) & pol$y >= min(c$y) & pol$y <= max(c$y))
  }, logical(1))
  caixas <- caixas[caixas$caixa %in% names(dentro)[dentro], , drop = FALSE]
  g <- ggplot2::ggplot() +
    ggiraph::geom_polygon_interactive(
      data = pol,
      ggplot2::aes(.data$x, .data$y, group = .data$grupo, subgroup = .data$anel, fill = .data$valor,
                   tooltip = .data$tip, data_id = .data$id),
      colour = "white", linewidth = 0.15
    )
  if (nrow(caixas) > 0) {
    g <- g + ggplot2::geom_polygon(data = caixas, ggplot2::aes(.data$x, .data$y, group = .data$caixa),
                                   fill = NA, colour = GRELHA, linewidth = 0.3)
  }
  cp <- contorno_principal(principal)
  if (!is.null(cp)) {
    g <- g + ggplot2::geom_polygon(data = cp, ggplot2::aes(.data$x, .data$y, group = paste(.data$id, .data$parte), subgroup = .data$anel),
                                   fill = NA, colour = TINTA, linewidth = 0.7)
  }
  # Valores dos dois lados do zero (uma variação): escala divergente com o
  # cinzento no zero; senão, sequencial de um só tom.
  r <- if (any(is.finite(pol$valor))) range(pol$valor, na.rm = TRUE) else c(NA_real_, NA_real_)
  # Menos uma casa que na tabela, salvo se assim as marcas da legenda se repetem.
  rotulos <- function(v) {
    l <- formatar(v, max(0, info$casas - 1))
    if (anyDuplicated(l[nzchar(l)])) l <- formatar(v, info$casas)
    l
  }
  escala <- if (all(is.finite(r)) && r[1] < 0 && r[2] > 0) {
    ggplot2::scale_fill_gradient2(low = DIV_NEG, mid = DIV_MEIO, high = SEQ_ESCURO, midpoint = 0, na.value = "#f2f2f2",
                                  labels = rotulos, name = quebrar(info$unidade, 20))
  } else {
    ggplot2::scale_fill_gradient(low = SEQ_CLARO, high = SEQ_ESCURO, na.value = "#f2f2f2",
                                 labels = rotulos, name = quebrar(info$unidade, 20))
  }
  g <- g + escala +
    ggplot2::coord_quickmap(expand = FALSE) +
    ggplot2::labs(x = NULL, y = NULL, caption = paste0(
      if (!any(is.finite(pol$valor))) "Sem valores neste nível para este ano: experimente um ano anterior ou outro nível.\n",
      "Fonte: ", info$fonte, ". Limites: CAOP (DGT).")) +
    tema_pels() +
    ggplot2::theme(axis.text = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank(),
                   legend.position = "right", legend.title = ggplot2::element_text(size = ggplot2::rel(0.8), colour = TINTA_2),
                   legend.key.height = ggplot2::unit(1.2, "cm"))
  # Poucas unidades (o mapa dentro de uma ULS ou região): nome de cada uma,
  # para a imagem exportada se ler sem tooltip.
  if (length(unique(pol$id)) <= 20) {
    r <- rotulos_mapa(pol)
    g <- g + ggplot2::geom_label(data = r, ggplot2::aes(.data$x, .data$y, label = quebrar(.data$nome, 14)),
                                 size = 2.6, colour = TINTA, fill = grDevices::adjustcolor("white", 0.75),
                                 label.size = 0, label.padding = ggplot2::unit(1.5, "pt"), lineheight = 0.9)
  }
  if (titulo) g <- g + ggplot2::labs(title = paste0(quebrar(info$nome, 70), ", ", rotulo_ano(ano, info$janela)), subtitle = subtitulo)
  # Altura da imagem exportada a partir da forma do mapa, para não sobrar
  # branco em cima e em baixo.
  dx <- diff(range(pol$x)) * cos(mean(range(pol$y)) * pi / 180)
  dy <- diff(range(pol$y))
  attr(g, "altura") <- min(MAPA_ALTURA, max(9, (FIG_LARGURA - 4) * dy / dx + 3.5))
  g
}

# Ponto para o nome de cada unidade: o centróide do maior anel exterior.
rotulos_mapa <- function(pol) {
  ext <- pol[sub(".*\\.", "", pol$anel) == "1" | !grepl("\\.", pol$anel), , drop = FALSE]
  if (nrow(ext) == 0) ext <- pol
  partes <- split(ext, paste(ext$id, ext$anel), drop = TRUE)
  cent <- do.call(rbind, lapply(partes, function(a) {
    x <- a$x; y <- a$y; x2 <- c(x[-1], x[1]); y2 <- c(y[-1], y[1])
    cr <- x * y2 - x2 * y
    ar <- sum(cr) / 2
    if (abs(ar) < 1e-12) return(data.frame(id = a$id[1], area = 0, x = mean(x), y = mean(y)))
    data.frame(id = a$id[1], area = abs(ar), x = sum((x + x2) * cr) / (6 * ar), y = sum((y + y2) * cr) / (6 * ar))
  }))
  cent <- cent[order(cent$id, -cent$area), , drop = FALSE]
  cent <- cent[!duplicated(cent$id), , drop = FALSE]
  cent$nome <- sub("^ULS ", "", nome_uni(cent$id))
  cent
}

MAPA_ECRA <- 13      # cm, altura da tela no ecrã
MAPA_ALTURA <- 18    # cm, altura da imagem exportada (largura FIG_LARGURA)

# Gráficos. Cada função devolve um ggplot, o mesmo para o ecrã (ggiraph, com
# tooltips) e para a descarga (ggsave a tamanho fixo). O texto é dimensionado
# para o tamanho de exportação: nomes longos quebram-se e a legenda fica fora da
# área do gráfico, por cima, para não se sobrepor às linhas.

# Paleta categórica validada (ver docs/desenho.md, secção 8): a ordem é fixa e
# cada unidade guarda a sua cor enquanto estiver selecionada.
CORES <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
TINTA <- "#191919"
TINTA_2 <- "#666666"
GRELHA <- "#e6e6e6"

FIG_LARGURA <- 18 # cm, a largura útil de uma página A4 com margens
FIG_ALTURA <- 10

tema_pels <- function(base = 10) {
  ggplot2::theme_minimal(base_size = base) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = TINTA),
      axis.text = ggplot2::element_text(colour = TINTA_2),
      axis.title = ggplot2::element_text(colour = TINTA_2, size = ggplot2::rel(0.9)),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = GRELHA, linewidth = 0.3),
      legend.position = "top",
      legend.justification = "left",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = ggplot2::rel(0.9)),
      plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.1)),
      plot.subtitle = ggplot2::element_text(colour = TINTA_2, size = ggplot2::rel(0.9)),
      plot.title.position = "plot",
      plot.caption = ggplot2::element_text(colour = TINTA_2, hjust = 0, size = ggplot2::rel(0.8)),
      plot.caption.position = "plot",
      plot.margin = ggplot2::margin(6, 10, 6, 6)
    )
}

quebrar <- function(x, largura = 40) vapply(strwrap_seguro(x, largura), paste, character(1), collapse = "\n")
strwrap_seguro <- function(x, largura) lapply(x, function(s) strwrap(s, largura))

# Rótulos de um eixo: as casas decimais que as marcas pedem (12,5 não é "12").
rotulos_eixo <- function(v) {
  f <- v[is.finite(v)]
  casas <- 0
  while (casas < 3 && any(abs(round(f, casas) - f) > 1e-9)) casas <- casas + 1
  formatar(v, casas)
}

formatar <- function(x, casas = 1) {
  ifelse(is.finite(x), formatC(x, format = "f", digits = casas, big.mark = " ", decimal.mark = ","), "")
}

# Evolução de um indicador: uma linha por unidade. `cores` é um vector nomeado
# id -> cor; `principal` desenha-se mais grossa.
fig_linha <- function(x, info, principal, cores, titulo = TRUE, conf = 0.95, quebras = NULL, subtitulo = NULL) {
  # A linha interrompe-se nos anos sem valor (suprimidos), em vez de os saltar.
  completa <- x
  x <- x[is.finite(x$valor), , drop = FALSE]
  x$nome <- quebrar(nome_uni(x$uni), 30)
  niveis <- unique(x$nome[order(x$uni != principal)])
  x$nome <- factor(x$nome, levels = niveis)
  cor_nome <- stats::setNames(cores[unique(x$uni[order(x$uni != principal)])], niveis)
  x$tip <- paste0(nome_uni(x$uni), "\n", rotulo_ano(x$ano, info$janela), ": ", formatar(x$valor, info$casas), " ", info$unidade,
                  ifelse(is.finite(x$li), paste0("\nIC ", conf * 100, "%: ", formatar(x$li, info$casas), " – ", formatar(x$ls, info$casas)), ""),
                  ifelse(nzchar(x$marca %||% ""), paste0(" ", x$marca), ""))
  x$esp <- ifelse(x$uni == principal, 1.1, 0.7)
  linha <- completa[completa$uni %in% x$uni & completa$ano >= min(x$ano) & completa$ano <= max(x$ano), , drop = FALSE]
  linha$nome <- factor(quebrar(nome_uni(linha$uni), 30), levels = niveis)
  linha$esp <- ifelse(linha$uni == principal, 1.1, 0.7)
  g <- ggplot2::ggplot(x, ggplot2::aes(.data$ano, .data$valor, colour = .data$nome, group = .data$nome)) +
    ggplot2::geom_line(data = linha, ggplot2::aes(linewidth = .data$esp), lineend = "round", na.rm = TRUE) +
    ggiraph::geom_point_interactive(ggplot2::aes(tooltip = .data$tip, data_id = paste(.data$uni, .data$ano)),
                                    size = 1.4, show.legend = FALSE) +
    ggplot2::scale_linewidth_identity() +
    ggplot2::scale_colour_manual(values = cor_nome, guide = legenda(length(niveis))) +
    ggplot2::scale_x_continuous(breaks = anos_eixo(x$ano)) +
    ggplot2::scale_y_continuous(labels = rotulos_eixo) +
    ggplot2::labs(x = if (!is.na(info$janela) && info$janela > 1) "Último ano do triénio" else NULL,
                  y = quebrar(info$unidade, 25), caption = paste("Fonte:", info$fonte)) +
    tema_pels()
  if (!is.null(quebras) && nrow(quebras) > 0) {
    g <- g + ggplot2::geom_vline(xintercept = quebras$ano - 0.5, linetype = "22", colour = TINTA_2, linewidth = 0.4) +
      ggplot2::labs(caption = paste0("Fonte: ", info$fonte, ". Linha tracejada: quebra de série (",
                                     paste0(quebras$ano - 1, "/", quebras$ano, collapse = ", "), ")."))
  }
  g <- titulos(g, info, titulo, subtitulo)
  if (length(niveis) == 1) g <- g + ggplot2::theme(legend.position = "none")
  g
}

titulos <- function(g, info, titulo, subtitulo) {
  if (titulo) g <- g + ggplot2::labs(title = quebrar(info$nome, 70))
  if (titulo && !is.null(subtitulo)) g <- g + ggplot2::labs(subtitle = subtitulo)
  g
}

# Colunas por ano (Censos): uma barra por unidade e ano, lado a lado.
fig_coluna <- function(x, info, principal, cores, titulo = TRUE, conf = 0.95, quebras = NULL, subtitulo = NULL) {
  x <- x[is.finite(x$valor), , drop = FALSE]
  x$nome <- quebrar(nome_uni(x$uni), 30)
  niveis <- unique(x$nome[order(x$uni != principal)])
  x$nome <- factor(x$nome, levels = niveis)
  cor_nome <- stats::setNames(cores[unique(x$uni[order(x$uni != principal)])], niveis)
  x$tip <- paste0(nome_uni(x$uni), "\n", x$ano, ": ", formatar(x$valor, info$casas), " ", info$unidade)
  g <- ggplot2::ggplot(x, ggplot2::aes(factor(.data$ano), .data$valor, fill = .data$nome, group = .data$nome)) +
    ggiraph::geom_col_interactive(ggplot2::aes(tooltip = .data$tip, data_id = paste(.data$uni, .data$ano)),
                                  position = ggplot2::position_dodge(width = 0.85, preserve = "single"), width = 0.75) +
    ggplot2::geom_hline(yintercept = 0, colour = TINTA_2, linewidth = 0.3) +
    ggplot2::scale_fill_manual(values = cor_nome, guide = legenda(length(niveis))) +
    ggplot2::scale_y_continuous(labels = rotulos_eixo) +
    ggplot2::labs(x = NULL, y = quebrar(info$unidade, 25), caption = paste("Fonte:", info$fonte)) +
    tema_pels()
  g <- titulos(g, info, titulo, subtitulo)
  if (length(niveis) == 1) g <- g + ggplot2::theme(legend.position = "none")
  g
}

# Pirâmide etária: barras da unidade principal (homens à esquerda, mulheres à
# direita) e, por cima, o contorno de cada comparador (% do total de cada um).
fig_piramide <- function(x, info, principal, cores, ano, titulo = TRUE, subtitulo = NULL) {
  x <- x[x$ano == ano & is.finite(x$pct), , drop = FALSE]
  x$grupo <- ifelse(x$idade >= 85, "85+", paste0(x$idade, "-", x$idade + 4))
  ordem <- unique(x$grupo[order(x$idade)])
  x$grupo <- factor(x$grupo, levels = ordem)
  x$y <- ifelse(x$sexo == "H", -x$pct, x$pct)
  x$sexo_nome <- ifelse(x$sexo == "H", "Homens", "Mulheres")
  x$tip <- paste0(nome_uni(x$uni), "\n", x$sexo_nome, " ", x$grupo, ": ", formatar(x$pct, 1), "% (",
                  formatar(x$v, 0), ")")
  p <- x[x$uni == principal, , drop = FALSE]
  comp <- x[x$uni != principal, , drop = FALSE]
  lim <- max(abs(x$y), na.rm = TRUE) * 1.05
  g <- ggplot2::ggplot() +
    ggiraph::geom_col_interactive(data = p, ggplot2::aes(.data$y, .data$grupo, tooltip = .data$tip, data_id = paste(.data$sexo, .data$grupo),
                                                         fill = quebrar(nome_uni(principal), 30)), width = 0.85) +
    ggplot2::geom_vline(xintercept = 0, colour = "white", linewidth = 0.6)
  if (nrow(comp) > 0) {
    # Contorno em escada: cada grupo é um degrau de altura inteira, para o
    # primeiro e o último grupo não ficarem a meio.
    comp$nome <- quebrar(nome_uni(comp$uni), 30)
    comp$i <- as.integer(comp$grupo)
    degraus <- rbind(transform(comp, yy = i - 0.5), transform(comp, yy = i + 0.5))
    degraus <- degraus[order(degraus$uni, degraus$sexo, degraus$yy, degraus$i), , drop = FALSE]
    nomes_comp <- unique(comp$nome)
    g <- g + ggplot2::geom_path(data = degraus, ggplot2::aes(.data$y, .data$yy, colour = .data$nome,
                                                             group = interaction(.data$uni, .data$sexo)),
                                linewidth = 0.6, linejoin = "mitre") +
      ggplot2::scale_colour_manual(values = stats::setNames(cores[unique(comp$uni)], nomes_comp),
                                   guide = legenda(length(nomes_comp) + 1L))
  }
  g <- g +
    ggplot2::scale_fill_manual(values = stats::setNames(cores[[principal]], quebrar(nome_uni(principal), 30))) +
    ggplot2::scale_x_continuous(limits = c(-lim, lim), labels = function(v) paste0(formatar(abs(v), 0), "%")) +
    ggplot2::annotate("text", x = -lim, y = length(ordem) + 0.9, label = "Homens", hjust = 0, colour = TINTA_2, size = 3.2) +
    ggplot2::annotate("text", x = lim, y = length(ordem) + 0.9, label = "Mulheres", hjust = 1, colour = TINTA_2, size = 3.2) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = "% da população", y = NULL, caption = paste("Fonte:", info$fonte)) +
    tema_pels() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   panel.grid.major.x = ggplot2::element_line(colour = GRELHA, linewidth = 0.3))
  if (titulo) g <- g + ggplot2::labs(title = paste0(info$nome, ", ", ano), subtitle = subtitulo)
  g
}

# Legenda em linhas de até três unidades, pela ordem principal -> comparadores,
# para nunca passar a margem da imagem exportada.
legenda <- function(n) ggplot2::guide_legend(ncol = min(n, 3L), byrow = TRUE)

anos_eixo <- function(anos) {
  r <- range(anos, na.rm = TRUE)
  passo <- if (diff(r) > 20) 5 else if (diff(r) > 8) 2 else 1
  seq(ceiling(r[1] / passo) * passo, r[2], by = passo)
}

# Para o ecrã: tela mais pequena que a de exportação, para o texto se ler num
# cartão de meia largura.
ECRA_LARGURA <- 13
ECRA_ALTURA <- 8.5
ULS_ECRA <- 17     # cm, altura da tela das 39 ULS no ecrã
ULS_ALTURA <- 22   # cm, altura da imagem exportada

girafe_pels <- function(g, largura = ECRA_LARGURA, altura = ECRA_ALTURA) {
  ggiraph::girafe(
    ggobj = g, width_svg = largura / 2.54, height_svg = altura / 2.54,
    options = list(
      ggiraph::opts_tooltip(css = "background:#191919;color:#fff;padding:6px 8px;border-radius:4px;font-size:12px;white-space:pre;"),
      ggiraph::opts_hover(css = "stroke-width:2px;"),
      ggiraph::opts_toolbar(saveaspng = FALSE),
      ggiraph::opts_sizing(rescale = TRUE)
    )
  )
}

# As 39 ULS do Continente ordenadas pelo valor, com o intervalo de confiança;
# a unidade principal e os comparadores que são ULS com a sua cor; linhas
# verticais para a região administrativa da unidade, o Continente e Portugal
# (e para a própria unidade, se não for uma ULS).
fig_uls <- function(x, info, principal, cores, linhas, ano, titulo = TRUE, conf = 0.95, subtitulo = NULL) {
  uls <- uls_continente()
  d <- x[x$uni %in% uls & is.finite(x$valor), , drop = FALSE]
  d <- d[order(d$valor), , drop = FALSE]
  d$nome <- factor(sub("^ULS ", "", nome_uni(d$uni)), levels = sub("^ULS ", "", nome_uni(d$uni)))
  d$cor <- ifelse(d$uni %in% names(cores), cores[d$uni], "#9a9a9a")
  d$tam <- ifelse(d$uni == principal, 2.6, ifelse(d$uni %in% names(cores), 2.2, 1.6))
  d$tip <- paste0(nome_uni(d$uni), "\n", rotulo_ano(ano, info$janela), ": ", formatar(d$valor, info$casas), " ", info$unidade,
                  ifelse(is.finite(d$li), paste0("\nIC ", conf * 100, "%: ", formatar(d$li, info$casas), " – ", formatar(d$ls, info$casas)), ""))
  l <- x[x$uni %in% linhas & is.finite(x$valor), , drop = FALSE]
  l$nome <- sub("^Região administrativa: ", "Região ", nome_uni(l$uni))
  l$cor <- ifelse(l$uni %in% names(cores), cores[l$uni], TINTA_2)
  n <- nrow(d)
  # Rótulos das linhas por cima das ULS, em degraus para não se sobreporem.
  l <- l[order(l$valor), , drop = FALSE]
  l$y <- n + 0.8 + seq_len(nrow(l)) * 1.1
  g <- ggplot2::ggplot(d, ggplot2::aes(y = .data$nome)) +
    ggplot2::geom_vline(data = l, ggplot2::aes(xintercept = .data$valor, colour = I(.data$cor)), linetype = "22", linewidth = 0.5) +
    ggplot2::geom_text(data = l, ggplot2::aes(x = .data$valor, y = .data$y, label = paste0(.data$nome, ": ", formatar(.data$valor, info$casas)),
                                              colour = I(.data$cor)), hjust = 0, nudge_x = 0, size = 2.9, inherit.aes = FALSE) +
    ggplot2::geom_segment(data = d[is.finite(d$li), , drop = FALSE],
                          ggplot2::aes(x = .data$li, xend = .data$ls, yend = .data$nome), colour = "#c8c8c8", linewidth = 0.6) +
    ggiraph::geom_point_interactive(ggplot2::aes(x = .data$valor, tooltip = .data$tip, data_id = .data$uni,
                                                 colour = I(.data$cor), size = I(.data$tam))) +
    ggplot2::scale_x_continuous(labels = rotulos_eixo) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.6, 1 + nrow(l) * 1.1))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = quebrar(info$unidade, 40), y = NULL,
                  caption = paste0("Fonte: ", info$fonte, ". ", rotulo_ano(ano, info$janela),
                                   if (any(is.finite(d$li))) paste0("; traço cinzento: IC ", conf * 100, "%") else "", ".")) +
    tema_pels(9) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   panel.grid.major.x = ggplot2::element_line(colour = GRELHA, linewidth = 0.3),
                   axis.text.y = ggplot2::element_text(size = 7))
  titulos(g, info, titulo, subtitulo)
}

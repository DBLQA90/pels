# Exportações: imagem (PNG, SVG) a partir do mesmo ggplot do ecrã, e dados
# (xlsx com uma folha de notas, csv).

guardar_figura <- function(g, ficheiro, formato = c("png", "svg"), largura = FIG_LARGURA, altura = FIG_ALTURA) {
  formato <- match.arg(formato)
  dev <- if (formato == "png") ragg::agg_png else svglite::svglite
  ggplot2::ggsave(ficheiro, g, device = dev, width = largura, height = altura, units = "cm",
                  dpi = if (formato == "png") 200 else 72, bg = "white")
  invisible(ficheiro)
}

# Tabela longa para descarga: uma linha por unidade e ano.
tabela_descarga <- function(x, info, sinais = NULL) {
  out <- data.frame(
    Unidade = nome_uni(x$uni), Ano = x$ano,
    Valor = round(x$valor, info$casas + 2),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  if (any(is.finite(x$li))) {
    out[["IC 95% inf."]] <- round(x$li, info$casas + 2)
    out[["IC 95% sup."]] <- round(x$ls, info$casas + 2)
  }
  if (any(is.finite(x$num))) {
    out$Numerador <- x$num
    out$Denominador <- x$den
  }
  if (!is.null(sinais)) out$Significancia <- sinais
  out
}

notas_descarga <- function(info, escolhas) {
  data.frame(
    Campo = c("Indicador", "Unidade de medida", "Definição", "Fonte", "Local", "Comparadores",
              "ULS que partilham municípios", "Versão NUTS", "Gerado em"),
    Valor = c(info$nome, info$unidade, info$definicao, info$fonte, nome_uni(escolhas$principal),
              paste(nome_uni(escolhas$comparadores), collapse = "; "),
              names(MODOS_PARTILHA)[match(escolhas$modo, MODOS_PARTILHA)],
              paste0("20", escolhas$versao), format(Sys.time(), "%Y-%m-%d %H:%M")),
    stringsAsFactors = FALSE
  )
}

guardar_xlsx <- function(tab, notas, ficheiro) {
  wb <- openxlsx2::wb_workbook()
  wb <- openxlsx2::wb_add_worksheet(wb, "Dados")
  wb <- openxlsx2::wb_add_data(wb, "Dados", tab)
  wb <- openxlsx2::wb_add_worksheet(wb, "Notas")
  wb <- openxlsx2::wb_add_data(wb, "Notas", notas)
  wb <- openxlsx2::wb_set_col_widths(wb, "Notas", cols = 1:2, widths = c(28, 90))
  openxlsx2::wb_save(wb, ficheiro, overwrite = TRUE)
  invisible(ficheiro)
}

guardar_csv <- function(tab, ficheiro) {
  # Ponto e vírgula e vírgula decimal: abre directamente no Excel português.
  utils::write.csv2(tab, ficheiro, row.names = FALSE, fileEncoding = "UTF-8", na = "")
  invisible(ficheiro)
}

nome_ficheiro <- function(id, uni, ext) {
  paste0("pels_", id, "_", uni, "_", format(Sys.Date(), "%Y%m%d"), ".", ext)
}

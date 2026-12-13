# Exportações: imagem (PNG, SVG) a partir do mesmo ggplot do ecrã, e dados
# (xlsx com uma folha de notas, csv).

guardar_figura <- function(g, ficheiro, formato = c("png", "svg"), largura = FIG_LARGURA, altura = FIG_ALTURA) {
  formato <- match.arg(formato)
  dev <- if (formato == "png") ragg::agg_png else svglite::svglite
  ggplot2::ggsave(ficheiro, g, device = dev, width = largura, height = altura, units = "cm",
                  dpi = if (formato == "png") 200 else 72, bg = "white")
  invisible(ficheiro)
}

# Tabela longa para descarga: uma linha por unidade e ano. As colunas do
# intervalo levam o nível de confiança escolhido.
tabela_descarga <- function(x, info, sinais = NULL, conf = 0.95, sexo = "HM") {
  out <- data.frame(
    Unidade = nome_uni(x$uni), Ano = x$ano,
    Valor = round(x$valor, info$casas + 2),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  if (!is.na(info$janela) && info$janela > 1) out[["Período"]] <- rotulo_ano(x$ano, info$janela)
  if (length(sexos_ind(info$id)) > 1) out$Sexo <- unname(SEXOS[sexo])
  out <- out[c(setdiff(names(out), "Valor"), "Valor")]
  if (any(is.finite(x$li))) {
    rot <- paste0("IC ", formatC(conf * 100, format = "fg"), "%")
    out[[paste(rot, "inf.")]] <- round(x$li, info$casas + 2)
    out[[paste(rot, "sup.")]] <- round(x$ls, info$casas + 2)
  }
  if (any(is.finite(x$num))) {
    out$Numerador <- x$num
    out$Denominador <- x$den
  }
  if (!is.null(sinais)) out$Significancia <- sinais
  if (any(nzchar(x$marca %||% ""))) out$Marca <- x$marca
  if (!is.null(x$razao) && any(nzchar(x$razao))) out$`Motivo sem valor` <- x$razao
  out
}

notas_descarga <- function(info, escolhas, sexo = "HM") {
  q <- quebras_ind(info$id, escolhas$anos)
  marcas <- NOTAS_MARCA[names(NOTAS_MARCA) %in% marcas_ind(info$id)]
  data.frame(
    Campo = c("Indicador", "Unidade de medida", "Definição", "Fonte", "Local", "Comparadores", "Sexo",
              "ULS que partilham municípios", "Versão NUTS", "Nível de confiança",
              if (!is.null(nota_base2020(info$id, escolhas$base2020, escolhas$anos))) "População média de 2021",
              if (!is.null(escolhas$causa)) campo_escolha(info$id),
              if (nrow(q) > 0) paste("Quebra de série", q$ano), names(marcas), "Gerado em"),
    Valor = c(info$nome, info$unidade, info$definicao, info$fonte, nome_uni(escolhas$principal),
              paste(nome_uni(escolhas$comparadores), collapse = "; "), unname(SEXOS[sexo]),
              rotulo_modo(escolhas$modo),
              paste0("20", escolhas$versao), paste0(formatC(escolhas$conf * 100, format = "fg"), "%"),
              if (!is.null(nota_base2020(info$id, escolhas$base2020, escolhas$anos))) {
                b <- escolhas$base2020 %||% BASE_2020_PADRAO
                paste0(names(BASES_2020)[match(b, BASES_2020)], ". ", TEXTO_BASES_2020[[b]])
              },
              if (!is.null(escolhas$causa)) rotulo_causa(info$id, escolhas$causa),
              q$nota, unname(marcas), format(Sys.time(), "%Y-%m-%d %H:%M")),
    stringsAsFactors = FALSE
  )
}

# As marcas que cada indicador pode ter.
marcas_ind <- function(id) {
  if (id %in% c("ev", "ev65", "q5", IND_TMP, names(IND_RELACIONADAS), "evitavel", "avpp")) return(c("‡", "*"))
  if (id %in% IND_CSP) return("†")
  if (id %in% c("ganho", "emp_sector")) return("≈")
  character(0)
}
campo_escolha <- function(id) switch(id, emp_sector = "Setor", escolaridade = "Nível de escolaridade", "Causa")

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
  # Ponto e vírgula e vírgula decimal: abre diretamente no Excel português.
  # Com marca BOM: sem ela o Excel lê o UTF-8 como Windows-1252 e estraga os acentos.
  con <- file(ficheiro, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  cat("\ufeff", file = con)
  utils::write.table(tab, con, sep = ";", dec = ",", row.names = FALSE, na = "", qmethod = "double")
  invisible(ficheiro)
}

nome_ficheiro <- function(id, uni, ext) {
  paste0("pels_", id, "_", uni, "_", format(Sys.Date(), "%Y%m%d"), ".", ext)
}

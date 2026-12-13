# Fichas dos indicadores no modelo da DSIA (Modelo BI Indicadores): os campos
# que a revisão para os Perfis marcou "sim". Uns vêm do catálogo (ind.csv),
# outros da fonte (fontes.csv), outros do indicador (ficha.csv: nome curto,
# tipo, códigos do INE, limitações), e o período disponível dos dados.

ficha_cat <- function() em_cache("cat:ficha", function() ler_csv_inst("cat", "ficha.csv"))
fontes_cat <- function() em_cache("cat:fontes", function() ler_csv_inst("cat", "fontes.csv"))

# Período com valores, por indicador: o primeiro e o último ano (nos triénios,
# o último ano do triénio), em Portugal ou, sem valores lá, no Continente. O pipeline guarda-o em periodos.parquet; sem esse ficheiro,
# calcula-se aqui (uns 20 s).
calcular_periodos <- function(ids = catalogo()$id[catalogo()$estado == "pronto"]) {
  r <- lapply(ids, function(id) {
    info <- ind_info(id)
    # Em Portugal; sem valores lá (CSP, IEFP), no Continente.
    a <- integer(0)
    for (u in c("pt", "pt1")) {
      v <- tryCatch({
        if (info$graf == "piramide") {
          p <- piramide(u, 1991:2030, "inteiro")
          data.frame(ano = p$ano, valor = p$v)
        } else calcular(id, u, 1991:2030, "inteiro")
      }, error = function(e) NULL)
      a <- if (is.null(v)) integer(0) else v$ano[is.finite(v$valor)]
      if (length(a)) break
    }
    data.frame(id = id, inicio = if (length(a)) as.integer(min(a)) else NA_integer_,
               fim = if (length(a)) as.integer(max(a)) else NA_integer_)
  })
  do.call(rbind, r)
}

periodos <- function() {
  em_cache("periodos", function() {
    f <- file.path(pasta_dados(), "periodos.parquet")
    if (file.exists(f)) as.data.frame(nanoparquet::read_parquet(f)) else calcular_periodos()
  })
}

rotulo_periodo <- function(id) {
  p <- periodos()
  p <- p[p$id == id, , drop = FALSE]
  if (nrow(p) == 0 || is.na(p$inicio)) return("")
  j <- ind_info(id)$janela
  if (ind_info(id)$fonte == "INE (Censos)") return(paste0("Censos de ", p$inicio, " a ", p$fim))
  paste0(rotulo_ano(p$inicio, j), " a ", rotulo_ano(p$fim, j))
}

desagregacao_geo <- function(id) {
  if (id %in% IND_CSP) return("ULS; uniões exatas de ULS (regiões, Continente)")
  if (id == "desemp") return(paste("Município do Continente; ULS; NUTS III e NUTS II do Continente; região administrativa;",
                                   "Continente (o IEFP não cobre os Açores nem a Madeira)"))
  paste("Município; ULS (nas que partilham municípios, por município inteiro ou pelos pesos das freguesias);",
        "NUTS III; NUTS II; região administrativa; Continente; Portugal")
}

desagregacao_dem <- function(id) {
  info <- ind_info(id)
  s <- sexos_ind(id)
  out <- c(if (length(s) > 1) "Sexo",
           switch(id, piramide = c("Sexo", "grupo etário quinquenal"), isf = "idade da mãe",
                  nasc_menor20 = , nasc_35mais = "idade da mãe (grupo do indicador)",
                  mort_prop_idade = "grupo etário", NULL),
           if (!is.null(escolhas_ctx(id)) || !is.null(causas_ind(id))) tolower(campo_escolha(id)))
  out <- unique(out)
  if (length(out) == 0) return("Nenhuma")
  out[1] <- paste0(toupper(substr(out[1], 1, 1)), substring(out[1], 2))
  paste(out, collapse = "; ")
}

desagregacao_tempo <- function(id) {
  info <- ind_info(id)
  if (info$fonte == "INE (Censos)") return("Censitária (decenal)")
  if (!is.na(info$janela) && as.integer(info$janela) > 1) return("Triénios móveis (anual)")
  if (id %in% CSP_ACUMULADO) return("Anual (ano civil, valor acumulado até dezembro)")
  if (id %in% IND_CSP) return("Anual (situação em dezembro; o ano corrente, o último mês publicado)")
  "Anual"
}

limitacoes <- function(id, nota) {
  q <- quebras_ind(id, c(1900L, 2100L))
  paste(c(if (!is.na(nota) && nzchar(nota)) nota, if (nrow(q) > 0) q$nota), collapse = " ")
}

#' As fichas dos indicadores com as colunas do modelo da DSIA.
#'
#' Uma linha por indicador do catálogo (`todos = FALSE`: só os disponíveis).
#' Os campos que a revisão marcou "não" (racional, tipo PNS, meta, ligação) e os
#' do SIARS ficam em branco, para a DSIA.
ficha_dsia <- function(todos = TRUE) {
  x <- catalogo()
  if (!todos) x <- x[x$estado == "pronto", , drop = FALSE]
  f <- ficha_cat()[match(x$id, ficha_cat()$id), , drop = FALSE]
  g <- fontes_cat()[match(f$grupo, fontes_cat()$grupo), , drop = FALSE]
  caps <- capitulos()
  vazio <- rep("", nrow(x))
  data <- tryCatch(sub("^dados-(\\d{4})(\\d{2})(\\d{2}).*$", "\\1-\\2-\\3", versao_dados()$tag), error = function(e) "")
  data.frame(
    `ID do indicador` = x$id,
    Tema = paste0(caps$pergunta[match(x$cap, caps$cap)], " — ", x$sec),
    Indicador = paste0(x$nome, " (", x$unidade, ")"),
    `Nome curto` = f$nome_curto,
    `Conceito / Definição` = x$definicao,
    `Racional / Relevância` = vazio,
    `Tipo de Indicador` = ifelse(is.na(f$tipo), "", f$tipo),
    `Tipo de Indicador (PNS 2021–2030)` = vazio,
    `Método de cálculo` = paste0(x$definicao, ifelse(as.logical(x$adim),
                                                      " Nas unidades com mais de um município: razão das somas (numeradores e denominadores somados).",
                                                      " Nas unidades com mais de um município: soma.")),
    `Meta / Objetivo / Intervalo esperado SIARS (se aplicável)` = vazio,
    `Fonte / Sistema de Informação` = x$fonte,
    `Origem dos dados primários` = ifelse(is.na(g$origem), "", g$origem),
    `Forma de recolha de dados` = ifelse(is.na(g$recolha), "", g$recolha),
    `Entidade responsável pelo tratamento dos dados` = ifelse(is.na(g$entidade), "", g$entidade),
    `Periodicidade de atualização` = ifelse(is.na(g$atualizacao), "", g$atualizacao),
    `Periodicidade de disponibilização` = ifelse(is.na(g$disponibilizacao), "", g$disponibilizacao),
    `Período temporal disponível` = vapply(x$id, function(i) if (x$estado[x$id == i] == "pronto") rotulo_periodo(i) else "", ""),
    `Desagregação geográfica` = vapply(x$id, desagregacao_geo, ""),
    `Desagregação demográfica` = vapply(x$id, desagregacao_dem, ""),
    `Desagregação temporal` = vapply(x$id, desagregacao_tempo, ""),
    `Código INE (se aplicável)` = ifelse(is.na(f$cod_ine), "", f$cod_ine),
    `Link de acesso (se aplicável)` = vazio,
    `Alinhamento estratégico` = ifelse(is.na(x$pls) | x$pls == "", "", paste0("Perfis Locais de Saúde (", x$pls, ")")),
    `Data da última atualização` = ifelse(x$estado == "pronto", data, ""),
    `Observações / Limitações` = mapply(limitacoes, x$id, f$limitacoes, USE.NAMES = FALSE),
    `Código SIARS (se aplicável)` = vazio,
    `Output do indicador (se aplicável)` = vazio,
    `Unidade de medida` = x$unidade,
    `url_bilhete_identidade SIARS (se aplicável)` = vazio,
    check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL
  )
}

#' Escreve as fichas num Excel com as colunas do modelo da DSIA.
guardar_ficha_dsia <- function(ficheiro, todos = TRUE) {
  t <- ficha_dsia(todos)
  wb <- openxlsx2::wb_workbook()
  wb <- openxlsx2::wb_add_worksheet(wb, "Perfis")
  wb <- openxlsx2::wb_add_data(wb, "Perfis", t)
  wb <- openxlsx2::wb_set_col_widths(wb, "Perfis", cols = seq_len(ncol(t)), widths = 28)
  wb <- openxlsx2::wb_add_cell_style(wb, "Perfis", dims = openxlsx2::wb_dims(rows = seq_len(nrow(t) + 1), cols = seq_len(ncol(t))),
                                     wrap_text = TRUE, vertical = "top")
  wb <- openxlsx2::wb_freeze_pane(wb, "Perfis", first_active_row = 2, first_active_col = 4)
  openxlsx2::wb_save(wb, ficheiro, overwrite = TRUE)
  invisible(ficheiro)
}

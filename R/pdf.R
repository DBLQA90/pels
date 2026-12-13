# Perfil em PDF, com a estrutura do Perfil Local de Saúde: capa, capítulos e
# secções, e por indicador o gráfico, uma tabela dos anos mais recentes, a
# definição, a fonte e as notas. As figuras são as mesmas das descargas.
#
# O R escreve um .qmd em markdown simples (sem código) e o Quarto converte-o
# em PDF com o Typst, que vem com o Quarto: não é preciso LaTeX. O Quarto vem
# também dentro do RStudio e do Positron; quarto_bin() procura-o lá quando
# não está no PATH.

quarto_bin <- function() {
  env <- Sys.getenv("QUARTO_PATH")
  candidatos <- c(
    env, Sys.which("quarto"),
    # Linux
    "/usr/lib/rstudio/resources/app/bin/quarto/bin/quarto",
    "/usr/lib/rstudio-server/bin/quarto/bin/quarto",
    "/usr/share/positron/resources/app/quarto/bin/quarto",
    "/opt/quarto/bin/quarto",
    # macOS
    "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto",
    "/Applications/Positron.app/Contents/Resources/app/quarto/bin/quarto",
    "/Applications/quarto/bin/quarto",
    # Windows
    file.path(Sys.getenv("ProgramFiles"), "RStudio", "resources", "app", "bin", "quarto", "bin", "quarto.exe"),
    file.path(Sys.getenv("ProgramFiles"), "Quarto", "bin", "quarto.exe"),
    file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "Quarto", "bin", "quarto.exe"),
    file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "Positron", "resources", "app", "quarto", "bin", "quarto.exe")
  )
  candidatos <- candidatos[nzchar(candidatos)]
  ok <- candidatos[file.exists(candidatos)]
  if (length(ok) == 0) return(NULL)
  normalizePath(ok[[1]], winslash = "/")
}

pdf_disponivel <- function() !is.null(quarto_bin())

# Primeira fonte sem serifa instalada (o Typst usa-a no corpo do texto).
fonte_pdf <- function() {
  inst <- unique(systemfonts::system_fonts()$family)
  pref <- c("Segoe UI", "Noto Sans", "Source Sans 3", "Open Sans", "DejaVu Sans", "Arial", "Helvetica", "Liberation Sans")
  pref[pref %in% inst][1] %||% "DejaVu Sans"
}

# Escapar texto para markdown do Quarto.
md <- function(x) gsub("([\\\\*_#`\\[\\]<>@$|~])", "\\\\\\1", x, perl = TRUE)

# Tabela markdown (pipe) com a primeira coluna à esquerda e as outras à direita.
tabela_md <- function(t) {
  cab <- paste0("| ", paste(md(names(t)), collapse = " | "), " |")
  ali <- paste0("|", paste(c(":---", rep("---:", ncol(t) - 1)), collapse = "|"), "|")
  linhas <- apply(t, 1, function(r) paste0("| ", paste(md(ifelse(is.na(r), "", r)), collapse = " | "), " |"))
  c(cab, ali, linhas)
}

# Tabela larga dos últimos `n` anos com valor, com marcas e sinais.
tabela_recente <- function(x, info, sinais = NULL, n = 6) {
  x$txt <- paste0(formatar(x$valor, info$casas), x$marca %||% "",
                  if (!is.null(sinais)) ifelse(is.na(sinais), "", paste0(" ", SINAIS[sinais])) else "")
  anos <- utils::tail(sort(unique(x$ano[is.finite(x$valor)])), n)
  u <- unique(x$uni)
  t <- data.frame(Unidade = nome_uni(u), check.names = FALSE)
  for (a in anos) t[[rotulo_ano(a, info$janela)]] <- x$txt[x$ano == a][match(u, x$uni[x$ano == a])]
  t
}

# Bloco que o Typst não parte entre páginas: o título fica com o gráfico e o
# gráfico com a tabela.
bloco_typst <- function(linhas) {
  c("```{=typst}", "#block(breakable: false, width: 100%)[", "```", "", linhas, "", "```{=typst}", "]", "```", "")
}

# Um indicador: figura(s) em `pasta`, e as linhas de markdown. `antes` são
# os títulos de capítulo ou secção que o precedem, para não ficarem sozinhos
# no fim de uma página.
seccao_indicador <- function(id, e, pasta, mapa = FALSE, antes = character(0)) {
  info <- ind_info(id)
  unis <- if (info$adim) c(e$principal, e$comparadores) else e$principal
  q <- quebras_ind(id, e$anos)
  linhas <- c(antes, paste0("### ", md(info$nome)), "")
  if (info$estado != "pronto") {
    return(bloco_typst(c(linhas, paste0("*", md(ESTADOS[[info$estado]]), ".* ", md(info$definicao), " Fonte: ", md(info$fonte), "."))))
  }
  sub <- paste(c(rotulo_causa(id, NULL), if (length(sexos_ind(id)) > 1) SEXOS[["HM"]]), collapse = " · ")
  if (!nzchar(sub)) sub <- NULL
  if (info$graf == "piramide") {
    x <- piramide(unis, e$anos, e$modo)
    ano <- max(x$ano[is.finite(x$v)])
    g <- fig_piramide(x, info, e$principal, e$cores, ano, titulo = FALSE)
    tab <- NULL
    notas <- character(0)
  } else {
    x <- calcular(id, unis, e$anos, e$modo, "HM", e$conf, base2020 = e$base2020 %||% BASE_2020_PADRAO)
    if (!any(is.finite(x$valor))) return(bloco_typst(c(linhas, "*Sem dados no período escolhido.*")))
    g <- switch(info$graf,
                coluna = fig_coluna(x, info, e$principal, e$cores, FALSE, e$conf, q),
                fig_linha(x, info, e$principal, e$cores, FALSE, e$conf, q))
    s <- NULL
    if (!is.na(e$referencia) && e$referencia %in% x$uni && any(is.finite(x$li))) {
      ref <- x$valor[x$uni == e$referencia][match(x$ano, x$ano[x$uni == e$referencia])]
      s <- significancia(x$li, x$ls, ref)
      s[x$uni == e$referencia] <- NA_character_
    }
    tab <- tabela_recente(x, info, s)
    notas <- c(notas_marca(x), notas_sem_valor(x),
               if (!is.null(nota_base2020(id, e$base2020, e$anos))) "População média de 2021: ver notas metodológicas.")
  }
  f <- paste0(id, ".png")
  guardar_figura(g, file.path(pasta, f), "png")
  linhas <- c(linhas, paste0("![](", f, "){width=95%}"), "")
  # As notas de quebra de série vão por extenso nas notas metodológicas.
  nota_q <- if (nrow(q) > 0) paste0("Quebra de série em ", paste(q$ano, collapse = " e "), " (ver notas metodológicas).")
  rodape <- paste(c(paste0("**Definição.** ", md(info$definicao)), paste0("**Fonte.** ", md(info$fonte), "."),
                    md(notas), md(nota_q)), collapse = " ")
  texto <- c(if (!is.null(tab)) c(paste0("*", md(info$unidade), if (!is.null(sub)) paste0(", ", md(tolower(sub))), "*"), "",
                                  tabela_md(tab), ""), rodape)
  com_mapa <- mapa && tem_mapa(id)
  if (!com_mapa) return(bloco_typst(c(linhas, texto)))
  # Ao lado do mapa cabem menos anos (menos ainda se forem triénios).
  if (!is.null(tab) && ncol(tab) > 5) {
    k <- if (info$janela > 1) 2 else 3
    tab <- tab[, c(1, (ncol(tab) - k):ncol(tab)), drop = FALSE]
    texto <- c(paste0("*", md(info$unidade), if (!is.null(sub)) paste0(", ", md(tolower(sub))), "*"), "", tabela_md(tab), "", rodape)
  }
  # Com mapa: tabela e notas à esquerda, mapa à direita, debaixo do gráfico.
  nivel <- nivel_padrao(id) # a unidade e os seus municípios (um município, com os da sua NUTS III); CSP por ULS
  mu <- unidades_mapa(nivel, e$principal, e$versao)
  v <- NULL
  for (ano in utils::head(sort(unique(x$ano[is.finite(x$valor)]), decreasing = TRUE), 5)) {
    v <- calcular(id, mu$unis, ano, e$modo, "HM", e$conf, base2020 = e$base2020 %||% BASE_2020_PADRAO)
    if (any(is.finite(v$valor))) break
  }
  if (is.null(v) || !any(is.finite(v$valor))) return(bloco_typst(c(linhas, texto)))
  gm <- fig_mapa(v, info, mu$ficheiro, e$principal, ano, titulo = FALSE)
  fm <- paste0(id, "_mapa.png")
  guardar_figura(gm, file.path(pasta, fm), "png", largura = 10, altura = attr(gm, "altura") * 10 / FIG_LARGURA)
  rot <- names(NIVEIS_MAPA)[match(nivel, NIVEIS_MAPA)]
  bloco_typst(c(linhas,
                "```{=typst}", "#grid(columns: (1.6fr, 1fr), column-gutter: 1.2em, [", "```", "", texto, "",
                "```{=typst}", "], [", "```", "",
                paste0("*", rotulo_ano(ano, info$janela), ", ", tolower(rot), "*"), "", paste0("![](", fm, "){width=100%}"), "",
                "```{=typst}", "])", "```"))
}

# Escreve o .qmd e as figuras em `pasta`; devolve o caminho do .qmd.
escrever_perfil <- function(e, ids, pasta, progresso = function(i, n, nome) NULL, mapas = TRUE, resumo = TRUE, formato = "typst") {
  formato <- match.arg(formato, c("typst", "docx"))
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  # Word: A4 e margens como no PDF (o modelo do pandoc é Letter).
  if (formato == "docx") file.copy(pasta_inst("cat", "referencia.docx"), file.path(pasta, "referencia.docx"))
  caps <- capitulos()
  # Só os indicadores já calculados: os outros estão na ficha técnica.
  ids <- ids[ids %in% catalogo()$id[catalogo()$estado == "pronto"]]
  if (length(ids) == 0) stop("Nenhum indicador disponível escolhido.", call. = FALSE)
  comp <- if (length(e$comparadores) > 0) paste(nome_uni(e$comparadores), collapse = ", ") else "nenhum"
  yaml <- c(
    "---",
    paste0('title: "Perfil Local de Saúde"'),
    paste0('subtitle: "', gsub('"', "'", nome_uni(e$principal)), '"'),
    paste0('date: "', format(Sys.Date()), '"'),
    'date-format: "DD/MM/YYYY"',
    "lang: pt",
    "format:",
    if (formato == "typst") c(
      "  typst:",
      "    papersize: a4",
      "    margin:",
      "      x: 1.8cm",
      "      y: 2cm",
      "    fontsize: 10pt",
      paste0('    mainfont: "', fonte_pdf(), '"')
    ) else c("  docx:", "    reference-doc: referencia.docx"),
    "    toc: true",
    "    toc-depth: 2",
    "    toc-title: \"Índice\"",
    "---", ""
  )
  partilha <- any(c(e$principal, e$comparadores) %in% uni_partilhadas())
  # A base de 2021 só se menciona se algum indicador escolhido a usa no período.
  usa_2021 <- any(vapply(ids, function(i) !is.null(nota_base2020(i, e$base2020, e$anos)), logical(1)))
  intro <- c(
    "## Sobre este perfil {.unnumbered}", "",
    paste0("**Local:** ", md(nome_uni(e$principal)), ". **Comparadores:** ", md(comp), ". ",
           "**Período:** ", min(e$anos), "–", max(e$anos), ". **Versão NUTS:** 20", e$versao, ". ",
           "**Nível de confiança:** ", formatC(e$conf * 100, format = "fg"), "%.",
           if (usa_2021) paste0(" **População média de 2021:** ", minuscula(names(BASES_2020)[match(e$base2020 %||% BASE_2020_PADRAO, BASES_2020)]), ".")),
    "",
    if (!is.na(e$referencia)) c(paste0("Nas tabelas, ", SINAIS[["sup"]], " e ", SINAIS[["inf"]], " marcam os valores significativamente ",
                                       "acima e abaixo de ", md(nome_uni(e$referencia)), "; ", SINAIS[["sem"]],
                                       " sem diferença significativa."), ""),
    if (partilha) c(paste0("**ULS que partilham municípios:** ", minuscula(rotulo_modo(e$modo)), "."), ""),
    "Os comparadores entram só nos indicadores que não dependem do tamanho da unidade (taxas, proporções, índices).", "",
    "{{< pagebreak >}}", ""
  )
  if (resumo) {
    progresso(0L, length(ids), "Quadro resumo")
    intro <- c(intro, seccao_resumo(e, intersect(ind_resumo()$id, ids), pasta, formato))
  }
  corpo <- character(0)
  n <- length(ids)
  i <- 0L
  for (k in caps$cap) {
    x <- ind_do_cap(k)
    x <- x[x$id %in% ids, , drop = FALSE]
    if (nrow(x) == 0) next
    ci <- caps[caps$cap == k, ]
    antes <- c(paste0("# ", md(ci$nome)), "", paste0("*", md(ci$pergunta), "*"), "")
    for (s in unique(x$sec)) {
      antes <- c(antes, paste0("## ", md(s)), "")
      for (id in x$id[x$sec == s]) {
        i <- i + 1L
        progresso(i, n, ind_info(id)$nome)
        corpo <- c(corpo, seccao_indicador(id, e, pasta, mapa = mapas, antes = antes))
        antes <- character(0)
      }
    }
    corpo <- c(corpo, "{{< pagebreak >}}", "")
  }
  qs <- quebras()
  fim <- c(
    "# Notas metodológicas {.unnumbered}", "",
    if (usa_2021) c(paste0("População média de 2021: as estimativas do INE mudam de série em 2021 (revistas com os Censos 2021) e o 31/12/2020 ",
                           "só existe na série anterior. Escolha deste perfil: ", minuscula(names(BASES_2020)[match(e$base2020 %||% BASE_2020_PADRAO, BASES_2020)]),
                           ". ", md(TEXTO_BASES_2020[[e$base2020 %||% BASE_2020_PADRAO]])), ""),
    paste0("Quebras de série: ", paste(md(unique(qs$nota)), collapse = " ")), "",
    sub("^### (.*)$", "## \\1 {.unnumbered}", readLines(pasta_inst("cat", "metodos.md"), encoding = "UTF-8")), "",
    paste0("Gerado pela aplicação pels em ", format(Sys.time(), "%d/%m/%Y %H:%M"), ".")
  )
  qmd <- file.path(pasta, "perfil.qmd")
  writeLines(enc2utf8(c(yaml, intro, corpo, fim)), qmd, useBytes = TRUE)
  qmd
}

#' Gera o perfil em PDF (Typst) ou em Word.
#'
#' `e` é a lista de escolhas da barra lateral (principal, comparadores,
#' referencia, modo, versao, anos, conf, cores), `ids` os indicadores e `mapas`
#' se os indicadores adimensionais levam o mapa ao lado da tabela (no Word, por
#' baixo).
perfil_documento <- function(e, ids, ficheiro, formato = c("typst", "docx"), mapas = TRUE,
                             progresso = function(i, n, nome) NULL, resumo = TRUE) {
  formato <- match.arg(formato)
  q <- quarto_bin()
  if (is.null(q)) stop("Não encontrei o Quarto. Instale-o (quarto.org) ou indique o caminho em QUARTO_PATH.", call. = FALSE)
  pasta <- tempfile("perfil_")
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE)
  qmd <- escrever_perfil(e, ids, pasta, progresso, mapas, resumo, formato)
  # Caminho absoluto, sem setwd: numa app partilhada, mudar a pasta de
  # trabalho mexe com todas as sessões.
  saida <- suppressWarnings(system2(q, c("render", shQuote(normalizePath(qmd)), "--to", formato, "--quiet"),
                                    stdout = TRUE, stderr = TRUE))
  ext <- if (formato == "typst") "pdf" else "docx"
  out <- file.path(pasta, paste0("perfil.", ext))
  if (!file.exists(out)) stop("O Quarto não gerou o ", toupper(ext), ":\n", paste(utils::tail(saida, 20), collapse = "\n"), call. = FALSE)
  file.copy(out, ficheiro, overwrite = TRUE)
  invisible(ficheiro)
}

perfil_pdf <- function(e, ids, ficheiro, mapas = TRUE, progresso = function(i, n, nome) NULL, resumo = TRUE) {
  perfil_documento(e, ids, ficheiro, "typst", mapas, progresso, resumo)
}

perfil_docx <- function(e, ids, ficheiro, mapas = TRUE, progresso = function(i, n, nome) NULL, resumo = TRUE) {
  perfil_documento(e, ids, ficheiro, "docx", mapas, progresso, resumo)
}

# Resumo do perfil no PDF: os aspetos a destacar e o quadro resumo, por capítulo,
# com o spine chart de cada indicador como imagem.
seccao_resumo <- function(e, ids, pasta, formato = "typst") {
  q <- if (length(ids)) suppressWarnings(quadro_resumo(e, ids)) else NULL
  if (is.null(q)) return(character(0))
  caps <- capitulos()
  ref <- if (!is.na(e$referencia)) nome_uni(e$referencia) else NULL
  out <- c("# Resumo do perfil", "")
  if (!is.null(ref)) {
    d <- destaques(q)
    grupo <- function(estado, titulo) {
      x <- d[d$estado %in% estado, , drop = FALSE]
      c(paste0("**", md(titulo), "**"), "",
        if (nrow(x) == 0) "Nenhum." else paste0("- ", md(vapply(seq_len(nrow(x)), function(i) frase_destaque(x[i, ], ref), character(1)))), "")
    }
    out <- c(out, "## Aspetos a destacar", "",
             grupo("pior", paste("Pior do que", ref)), grupo("melhor", paste("Melhor do que", ref)),
             grupo(c("acima", "abaixo"), "Outras diferenças significativas (sem polaridade)"),
             "*Diferenças estatisticamente significativas no último período com valor, ordenadas pela diferença relativa.*", "")
  }
  out <- c(out, "## Quadro resumo", "",
           paste0("*", md(paste0("Gráfico: as 39 ULS do Continente, do mínimo ao máximo (cinzento claro) e a metade do meio (cinzento); ",
                                 "o círculo é o local (verde melhor, vermelho pior, cinzento sem diferença, azul acima ou abaixo sem polaridade, ",
                                 "branco sem comparação)", if (!is.null(ref)) paste0("; o traço, ", ref) else "",
                                 ". Nos indicadores com polaridade, o pior à esquerda.")), "*"), "")
  dir.create(file.path(pasta, "spine"), showWarnings = FALSE)
  for (k in unique(q$cap)) {
    x <- q[q$cap == k, , drop = FALSE]
    cab <- c("Indicador", "Período", nome_uni(e$principal),
             vapply(e$comparadores, function(u) if (identical(u, e$referencia)) paste0(nome_uni(u), " (ref.)") else nome_uni(u), ""), "ULS")
    linhas <- vapply(seq_len(nrow(x)), function(i) {
      l <- x[i, ]
      # O Word nem sempre mostra SVG: aí vai em PNG. Sem ULS para comparar
      # (o ano mais recente só existe para Portugal, por exemplo), um traço.
      tem_spine <- !is.null(spine_geom(l, 160, 20))
      if (!tem_spine) {
        f <- NULL
      } else if (formato == "docx") {
        f <- file.path("spine", paste0(l$id, ".png"))
        spine_png(l, file.path(pasta, f), largura = 160, altura = 20)
      } else {
        f <- file.path("spine", paste0(l$id, ".svg"))
        writeLines(spine_svg(l, ref, largura = 160, altura = 20), file.path(pasta, f))
      }
      comp <- vapply(e$comparadores, function(u) { v <- l$comp[[1]][u]; if (is.finite(v)) formatar(v, l$casas) else "—" }, "")
      nome <- paste0(md(l$nome), if (!is.na(l$escolha)) paste0(" (", md(tolower(l$escolha)), ")") else "", " (", md(l$unidade), ")")
      local <- paste0(formatar(l$valor, l$casas), md(l$marca), if (l$estado != "nao") paste0(" ", CURTO_ESTADO[[l$estado]]) else "")
      paste0("| ", paste(c(nome, l$periodo, local, comp, if (is.null(f)) "—" else paste0("![](", f, "){width=", if (formato == "docx") "26mm" else "34mm", "}")), collapse = " | "), " |")
    }, "")
    out <- c(out, paste0("### ", md(caps$nome[caps$cap == k])), "",
             paste0("| ", paste(md(cab), collapse = " | "), " |"),
             # Larguras relativas pelo número de traços (o Quarto quebra as linhas longas).
             paste0("|", paste(c(strrep("-", 28), strrep("-", 12), paste0(strrep("-", 17), ":"), rep(paste0(strrep("-", 12), ":"), length(cab) - 4),
                                 strrep("-", 20)),
                               collapse = "|"), "|"),
             linhas, "")
  }
  c(out, "{{< pagebreak >}}", "")
}

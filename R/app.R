# A aplicação: barra de cima com a estrutura do Perfil Local de Saúde, barra
# do lado esquerdo com as escolhas.

pagina_capitulo <- function(cap) {
  x <- ind_do_cap(cap)
  info <- capitulos()[capitulos()$cap == cap, ]
  secoes <- lapply(unique(x$sec), function(s) {
    xs <- x[x$sec == s, , drop = FALSE]
    blocos <- lapply(xs$id, function(i) {
      shiny::conditionalPanel(
        sprintf("(input['barra-ind_%s'] || []).indexOf('%s') > -1", cap, i),
        bloco_ui(paste0("b_", i), i)
      )
    })
    shiny::tagList(shiny::tags$h4(class = "mt-4 mb-3", s), bslib::layout_column_wrap(width = "460px", heights_equal = "row", !!!blocos))
  })
  bslib::nav_panel(
    info$nome, value = cap,
    shiny::div(class = "container-fluid",
               shiny::tags$h2(info$nome, shiny::tags$small(class = "text-muted ms-2 fs-5", info$pergunta)),
               shiny::uiOutput(paste0("titulo_", cap)),
               secoes)
  )
}

pagina_inicio <- function() {
  caps <- capitulos()
  cat_ <- catalogo()
  cartoes <- lapply(seq_len(nrow(caps)), function(i) {
    k <- caps$cap[i]
    n <- table(factor(cat_$estado[cat_$cap == k], levels = names(ESTADOS)))
    bslib::card(
      bslib::card_header(caps$nome[i]),
      bslib::card_body(shiny::tags$p(caps$pergunta[i]),
                       shiny::tags$small(class = "text-muted",
                                         paste0(n[["pronto"]], " disponíveis, ", n[["migrar"]], " em migração, ", n[["falta"]], " sem fonte")))
    )
  })
  bslib::nav_panel(
    "Início", value = "inicio",
    shiny::div(class = "container-fluid",
               shiny::tags$h2("Perfil Local de Saúde"),
               shiny::tags$p(class = "lead", "Indicadores demográficos, socioeconómicos e de saúde para municípios, ULS e regiões, ",
                             "organizados como os Perfis Locais de Saúde."),
               shiny::tags$p("Escolha o local e os comparadores na barra do lado esquerdo; os capítulos estão na barra de cima."),
               bslib::layout_column_wrap(width = "240px", !!!cartoes),
               shiny::tags$p(class = "mt-4", "O quadro resumo e os aspetos a destacar do local escolhido estão em ",
                             shiny::actionLink("ir_resumo", "Resumo do perfil"), "."))
  )
}

pagina_simples <- function(titulo, valor, ...) {
  bslib::nav_panel(titulo, value = valor, shiny::div(class = "container-fluid", shiny::tags$h2(titulo), ...))
}

pels_ui <- function() {
  caps <- capitulos()
  bslib::page_navbar(
    id = "nav",
    title = "Perfil Local de Saúde",
    window_title = "Perfil Local de Saúde",
    theme = bslib::bs_theme(version = 5, primary = CORES[[1]], "navbar-bg" = "#ffffff",
                            base_font = bslib::font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif")),
    sidebar = barra_ui("barra"),
    fillable = FALSE,
    pagina_inicio(),
    !!!lapply(caps$cap, pagina_capitulo),
    pagina_simples("Resumo do perfil", "resumo",
                   shiny::uiOutput("resumo_titulo"),
                   shiny::tags$h4(class = "mt-3 mb-3", "Aspetos a destacar"),
                   shiny::uiOutput("resumo_destaques"),
                   shiny::tags$h4(class = "mt-4 mb-2", "Quadro resumo"),
                   shiny::uiOutput("resumo_legenda"),
                   shiny::uiOutput("resumo_quadro")),
    bslib::nav_menu(
      "Mais", align = "right",
      bslib::nav_panel("Ficha técnica", value = "ficha", ficha_ui()),
      bslib::nav_panel("Ligações", value = "ligacoes", shiny::div(class = "container-fluid", shiny::tags$h2("Ligações"), ligacoes_ui())),
      bslib::nav_panel("Explorar", value = "explorar", shiny::div(
        class = "container-fluid", shiny::tags$h2("Explorar"),
        shiny::tags$p("As ferramentas avançadas da aplicação de mortalidade (previsão avançada, diagnóstico, funil, mortalidade semanal) ",
                      "ficam aqui enquanto não se decide onde as pôr. Por agora, continuam nessa aplicação.")))
    )
  )
}

# Ficha técnica: os métodos (inst/cat/metodos.md, o mesmo texto do PDF), as
# marcas e, por indicador, a definição, a fonte, o período e as quebras.
ficha_ui <- function() {
  shiny::div(
    class = "container-fluid",
    shiny::tags$h2("Ficha técnica"),
    shiny::div(style = "max-width: 60rem", shiny::HTML(shiny::markdown(metodos_md())),
               shiny::tags$h3("Marcas nos valores"),
               shiny::tags$ul(lapply(names(NOTAS_MARCA), function(m) shiny::tags$li(shiny::tags$strong(m), " ", NOTAS_MARCA[[m]]))),
               shiny::tags$p(class = "text-muted small", paste0("Dados: versão ", versao_dados()$tag, "."))),
    shiny::tags$h3(class = "mt-4", "Indicadores"),
    reactable::reactableOutput("ficha")
  )
}

metodos_md <- function() paste(readLines(pasta_inst("cat", "metodos.md"), encoding = "UTF-8"), collapse = "\n")

POLARIDADES <- c(maior_melhor = "Mais é melhor", menor_melhor = "Menos é melhor", neutra = "Neutra")

tabela_ficha <- function() {
  x <- catalogo()
  caps <- capitulos()
  qs <- vapply(x$id, function(id) {
    q <- quebras_ind(id, c(1900L, 2100L))
    if (nrow(q) == 0) "" else paste(q$nota, collapse = " ")
  }, character(1))
  t <- data.frame(`Capítulo` = caps$nome[match(x$cap, caps$cap)], `Secção` = x$sec, Indicador = x$nome,
                  PLS = x$pls, Unidade = x$unidade,
                  `Período` = ifelse(!is.na(x$janela) & as.integer(x$janela) > 1, "Triénio", "Ano"),
                  Sexo = gsub(";", ", ", x$sexos), Polaridade = unname(POLARIDADES[x$polaridade]),
                  `Definição` = x$definicao, Fonte = x$fonte, `Quebras de série` = qs,
                  Estado = unname(ESTADOS[x$estado]), check.names = FALSE)
  reactable::reactable(t, groupBy = "Capítulo", searchable = TRUE, compact = TRUE, pagination = FALSE,
                       language = reactable::reactableLang(searchPlaceholder = "Procurar"),
                       columns = list(`Capítulo` = reactable::colDef(minWidth = 200), `Definição` = reactable::colDef(minWidth = 320),
                                      Indicador = reactable::colDef(minWidth = 220), `Quebras de série` = reactable::colDef(minWidth = 220)))
}

ligacoes_ui <- function() {
  l <- ler_csv_inst("cat", "ligacoes.csv")
  shiny::tagList(lapply(split(l, factor(l$grupo, levels = unique(l$grupo))), function(g) {
    shiny::tagList(shiny::tags$h5(class = "mt-3", g$grupo[[1]]),
                   shiny::tags$ul(lapply(seq_len(nrow(g)), function(i) shiny::tags$li(shiny::tags$a(href = g$url[i], target = "_blank", g$nome[i])))))
  }))
}

pels_server <- function(input, output, session) {
  escolhas <- barra_server("barra")
  for (i in catalogo()$id) bloco_server(paste0("b_", i), i, escolhas)

  for (k in capitulos()$cap) local({
    cap <- k
    output[[paste0("titulo_", cap)]] <- shiny::renderUI({
      e <- escolhas()
      comp <- if (length(e$comparadores) > 0) paste("Comparadores:", paste(nome_uni(e$comparadores), collapse = ", ")) else "Sem comparadores"
      shiny::tags$p(class = "text-muted", shiny::tags$strong(nome_uni(e$principal)), " · ", comp, " · ",
                    min(e$anos), "–", max(e$anos))
    })
  })

  shiny::observeEvent(input$ir_resumo, bslib::nav_select("nav", "resumo"))
  # Calculado só quando a página está aberta (as saídas escondidas não pedem),
  # e guardado por conjunto de escolhas.
  quadro <- shiny::reactive({
    e <- escolhas()
    shiny::withProgress(message = "A calcular o quadro resumo", value = 0.3, quadro_resumo(e))
  }) |> shiny::bindCache(escolhas()$principal, escolhas()$comparadores, escolhas()$referencia, escolhas()$modo,
                         escolhas()$anos, escolhas()$conf, escolhas()$base2020)
  output$resumo_titulo <- shiny::renderUI({
    e <- escolhas()
    shiny::tags$p(class = "text-muted", shiny::tags$strong(nome_uni(e$principal)), " · último período com valor até ", max(e$anos),
                  " · referência: ", if (is.na(e$referencia)) "nenhuma" else nome_uni(e$referencia))
  })
  output$resumo_destaques <- shiny::renderUI(destaques_ui(quadro(), escolhas()))
  output$resumo_legenda <- shiny::renderUI(legenda_resumo(escolhas()))
  output$resumo_quadro <- shiny::renderUI({
    q <- quadro()
    shiny::validate(shiny::need(!is.null(q), "Sem valores para o local escolhido."))
    tabela_resumo(q, escolhas())
  })

  output$ficha <- reactable::renderReactable(tabela_ficha())
}

#' Abre a aplicação.
pels_app <- function(...) {
  shiny::shinyApp(pels_ui(), pels_server, ...)
}

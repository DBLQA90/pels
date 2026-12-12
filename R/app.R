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
               shiny::tags$h4(class = "mt-4", "Aspetos a destacar"),
               shiny::tags$p(class = "text-muted", "Gerados a partir das diferenças significativas face à referência: entram com o quadro resumo."))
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
    pagina_simples("Num relance", "resumo",
                   shiny::tags$p(class = "text-muted", "Quadro resumo: o valor do local, dos comparadores e da melhor e pior ULS do Continente em cada indicador. Entra quando os capítulos estiverem completos.")),
    bslib::nav_menu(
      "Mais", align = "right",
      bslib::nav_panel("Ficha técnica", value = "ficha", shiny::div(class = "container-fluid", shiny::tags$h2("Ficha técnica"), reactable::reactableOutput("ficha"))),
      bslib::nav_panel("Ligações", value = "ligacoes", shiny::div(class = "container-fluid", shiny::tags$h2("Ligações"), ligacoes_ui())),
      bslib::nav_panel("Explorar", value = "explorar", shiny::div(
        class = "container-fluid", shiny::tags$h2("Explorar"),
        shiny::tags$p("As ferramentas avançadas da aplicação de mortalidade (previsão avançada, diagnóstico, funil, mortalidade semanal) ",
                      "ficam aqui enquanto não se decide onde as pôr. Por agora, continuam nessa aplicação.")))
    )
  )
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

  output$ficha <- reactable::renderReactable({
    x <- catalogo()
    caps <- capitulos()
    t <- data.frame(`Capítulo` = caps$nome[match(x$cap, caps$cap)], `Secção` = x$sec, Indicador = x$nome,
                    PLS = x$pls, Unidade = x$unidade, `Definição` = x$definicao, Fonte = x$fonte,
                    Estado = unname(ESTADOS[x$estado]), check.names = FALSE)
    reactable::reactable(t, groupBy = "Capítulo", searchable = TRUE, compact = TRUE, pagination = FALSE,
                         columns = list(`Definição` = reactable::colDef(minWidth = 320), Indicador = reactable::colDef(minWidth = 220)))
  })
}

#' Abre a aplicação.
pels_app <- function(...) {
  shiny::shinyApp(pels_ui(), pels_server, ...)
}

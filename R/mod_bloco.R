# Bloco de indicador: gráfico, tabela, nota, fonte e descargas. Um por
# indicador do catálogo; os que ainda não estão prontos mostram o seu estado.

bloco_ui <- function(id, ind) {
  ns <- shiny::NS(id)
  info <- ind_info(ind)
  cabecalho <- bslib::card_header(
    class = "d-flex justify-content-between align-items-center",
    shiny::tags$span(info$nome, if (!is.na(info$pls) && nzchar(info$pls)) shiny::tags$small(class = "text-muted ms-2", info$pls)),
    if (info$estado == "pronto") {
      bslib::popover(
        shiny::tags$a(href = "#", shiny::icon("download"), " Descarregar", class = "small"),
        title = "Descarregar",
        shiny::downloadLink(ns("png"), "Imagem PNG"), shiny::tags$br(),
        shiny::downloadLink(ns("svg"), "Imagem SVG"), shiny::tags$br(),
        shiny::downloadLink(ns("xlsx"), "Tabela Excel (com notas)"), shiny::tags$br(),
        shiny::downloadLink(ns("csv"), "Tabela CSV")
      )
    }
  )
  if (info$estado != "pronto") {
    return(bslib::card(
      class = "border-dashed", cabecalho,
      bslib::card_body(shiny::tags$p(class = "text-muted mb-1", ESTADOS[[info$estado]]),
                       shiny::tags$small(class = "text-muted", paste0(info$definicao, " Fonte: ", info$fonte, ".")))
    ))
  }
  extra <- if (info$graf == "piramide") shiny::selectInput(ns("ano_pir"), "Ano", choices = NULL, width = "120px")
  bslib::card(
    full_screen = TRUE, cabecalho,
    bslib::navset_card_underline(
      bslib::nav_panel("Gráfico", extra, ggiraph::girafeOutput(ns("graf"), height = "330px")),
      bslib::nav_panel("Tabela", reactable::reactableOutput(ns("tab")))
    ),
    bslib::card_footer(shiny::tags$small(class = "text-muted", info$definicao, " ", shiny::textOutput(ns("nota"), inline = TRUE)))
  )
}

bloco_server <- function(id, ind, escolhas) {
  info <- ind_info(ind)
  if (info$estado != "pronto") return(invisible(NULL))
  shiny::moduleServer(id, function(input, output, session) {
    unis <- shiny::reactive({
      e <- escolhas()
      if (info$adim) c(e$principal, e$comparadores) else e$principal
    })

    dados_ind <- shiny::reactive({
      e <- escolhas()
      if (info$graf == "piramide") {
        piramide(unis(), e$anos, e$modo)
      } else {
        calcular(ind, unis(), e$anos, e$modo, conf = e$conf)
      }
    }) |> shiny::bindCache(ind, unis(), escolhas()$anos, escolhas()$modo, escolhas()$conf)

    if (info$graf == "piramide") {
      shiny::observe({
        anos <- sort(unique(dados_ind()$ano[is.finite(dados_ind()$v)]), decreasing = TRUE)
        sel <- shiny::isolate(input$ano_pir)
        shiny::updateSelectInput(session, "ano_pir", choices = anos,
                                 selected = if (!is.null(sel) && sel %in% anos) sel else anos[1])
      })
    }

    figura <- function(titulo) {
      e <- escolhas()
      x <- dados_ind()
      switch(info$graf,
             piramide = { shiny::req(input$ano_pir); fig_piramide(x, info, e$principal, e$cores, as.integer(input$ano_pir), titulo) },
             coluna = fig_coluna(x, info, e$principal, e$cores, titulo),
             fig_linha(x, info, e$principal, e$cores, titulo))
    }

    sinais <- shiny::reactive({
      e <- escolhas()
      x <- dados_ind()
      if (info$graf == "piramide" || is.na(e$referencia) || !e$referencia %in% x$uni) return(NULL)
      ref <- x$valor[x$uni == e$referencia][match(x$ano, x$ano[x$uni == e$referencia])]
      s <- significancia(x$li, x$ls, ref)
      s[x$uni == e$referencia] <- NA_character_
      s
    })

    tabela <- shiny::reactive({
      x <- dados_ind()
      if (info$graf == "piramide") {
        shiny::req(input$ano_pir)
        x <- x[x$ano == as.integer(input$ano_pir), , drop = FALSE]
        return(data.frame(Unidade = nome_uni(x$uni), Ano = x$ano, Sexo = ifelse(x$sexo == "H", "Homens", "Mulheres"),
                          Idade = ifelse(x$idade >= 85, "85+", paste0(x$idade, "-", x$idade + 4)),
                          `População` = x$v, `%` = round(x$pct, 2), check.names = FALSE))
      }
      tabela_descarga(x, info, sinais())
    })

    output$graf <- ggiraph::renderGirafe(girafe_pels(figura(titulo = FALSE)))

    output$tab <- reactable::renderReactable({
      x <- dados_ind()
      e <- escolhas()
      if (info$graf == "piramide") return(reactable::reactable(tabela(), compact = TRUE, pagination = TRUE, defaultPageSize = 18))
      s <- sinais()
      x$txt <- paste0(formatar(x$valor, info$casas), if (!is.null(s)) ifelse(is.na(s), "", paste0(" ", SINAIS[s])) else "")
      anos <- sort(unique(x$ano[is.finite(x$valor)]), decreasing = TRUE)
      larga <- data.frame(Unidade = nome_uni(unique(x$uni)), check.names = FALSE)
      for (a in anos) larga[[as.character(a)]] <- x$txt[x$ano == a][match(unique(x$uni), x$uni[x$ano == a])]
      cols <- stats::setNames(lapply(as.character(anos), function(a) reactable::colDef(align = "right", minWidth = 70)), as.character(anos))
      cols$Unidade <- reactable::colDef(sticky = "left", minWidth = 200)
      reactable::reactable(larga, columns = cols, compact = TRUE, bordered = FALSE, striped = TRUE, pagination = FALSE)
    })

    output$nota <- shiny::renderText({
      e <- escolhas()
      partes <- c(
        paste0("Unidade: ", info$unidade, "."),
        if (!info$adim && length(e$comparadores) > 0) "Contagem: sem comparadores.",
        if (!is.na(e$referencia) && info$graf != "piramide" && !is.null(sinais()))
          paste0("Na tabela, ▲ ▼ = face a ", nome_uni(e$referencia), ": acima, abaixo ou sem diferença significativa (IC ", e$conf * 100, "%)."),
        if (any(unis() %in% uni_partilhadas())) paste0("ULS partilhadas: ", names(MODOS_PARTILHA)[match(e$modo, MODOS_PARTILHA)], ".")
      )
      paste(partes, collapse = " ")
    })

    descarga_fig <- function(fmt) shiny::downloadHandler(
      filename = function() nome_ficheiro(ind, escolhas()$principal, fmt),
      content = function(file) guardar_figura(figura(titulo = TRUE), file, fmt)
    )
    output$png <- descarga_fig("png")
    output$svg <- descarga_fig("svg")
    output$xlsx <- shiny::downloadHandler(
      filename = function() nome_ficheiro(ind, escolhas()$principal, "xlsx"),
      content = function(file) guardar_xlsx(tabela(), notas_descarga(info, escolhas()), file)
    )
    output$csv <- shiny::downloadHandler(
      filename = function() nome_ficheiro(ind, escolhas()$principal, "csv"),
      content = function(file) guardar_csv(tabela(), file)
    )
  })
}

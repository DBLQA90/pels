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
        shiny::tags$small(class = "text-muted", "Imagem da vista aberta (gráfico ou mapa):"), shiny::tags$br(),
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
  sexos <- sexos_ind(ind)
  controlos <- shiny::div(
    class = "d-flex gap-3 align-items-end flex-wrap",
    if (!is.null(causas_ind(ind))) shiny::selectizeInput(ns("causa"), NULL, causas_ind(ind), selected = causa_padrao(ind), width = "420px"),
    if (length(sexos) > 1) shiny::radioButtons(ns("sexo"), NULL, stats::setNames(sexos, SEXOS[sexos]), inline = TRUE),
    if (info$graf == "piramide") shiny::selectInput(ns("ano_pir"), "Ano", choices = NULL, width = "120px")
  )
  paineis <- list(
    bslib::nav_panel("Gráfico", value = "graf", ggiraph::girafeOutput(ns("graf"), height = "330px")),
    bslib::nav_panel("Tabela", value = "tab", reactable::reactableOutput(ns("tab")))
  )
  if (tem_mapa(ind)) {
    paineis <- c(paineis, list(bslib::nav_panel(
      "Mapa", value = "mapa",
      shiny::div(class = "d-flex gap-3 flex-wrap",
                 shiny::selectInput(ns("nivel"), "Nível", niveis_mapa(ind), selected = nivel_padrao(ind), width = "200px"),
                 shiny::selectInput(ns("ano_mapa"), if (info$janela > 1) "Triénio" else "Ano", choices = NULL, width = "130px")),
      ggiraph::girafeOutput(ns("mapa"), height = "400px")
    )))
    # As ULS do Continente lado a lado, com a região, o Continente e Portugal.
    paineis <- c(paineis, list(bslib::nav_panel(
      "ULS, região e Continente", value = "uls",
      shiny::selectInput(ns("ano_uls"), if (info$janela > 1) "Triénio" else "Ano", choices = NULL, width = "130px"),
      ggiraph::girafeOutput(ns("uls"), height = "560px")
    )))
  }
  bslib::card(
    full_screen = TRUE, cabecalho,
    controlos,
    bslib::navset_card_underline(id = ns("vista"), !!!paineis),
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
    sexo <- shiny::reactive(input$sexo %||% "HM")
    causa <- shiny::reactive(if (!is.null(causas_ind(ind))) input$causa %||% causa_padrao(ind))

    dados_ind <- shiny::reactive({
      e <- escolhas()
      if (info$graf == "piramide") {
        piramide(unis(), e$anos, e$modo)
      } else {
        calcular(ind, unis(), e$anos, e$modo, sexo(), conf = e$conf, base2020 = e$base2020 %||% BASE_2020_PADRAO, causa = causa())
      }
    }) |> shiny::bindCache(ind, unis(), escolhas()$anos, escolhas()$modo, escolhas()$conf, escolhas()$base2020, sexo(), causa())

    # Para os observadores: um erro num observador fecha a sessão inteira; numa
    # saída, só mostra a mensagem nesse bloco.
    dados_seguros <- function() tryCatch(dados_ind(), error = function(err) NULL)

    if (info$graf == "piramide") {
      shiny::observe({
        x <- dados_seguros()
        shiny::req(x)
        anos <- sort(unique(x$ano[is.finite(x$v)]), decreasing = TRUE)
        sel <- shiny::isolate(input$ano_pir)
        shiny::updateSelectInput(session, "ano_pir", choices = anos,
                                 selected = if (!is.null(sel) && sel %in% anos) sel else anos[1])
      })
    }

    subtitulo <- shiny::reactive({
      e <- escolhas()
      c_ <- c(rotulo_causa(ind, causa()), if (length(sexos_ind(ind)) > 1) SEXOS[[sexo()]])
      p <- if (any(unis() %in% uni_partilhadas())) paste0("ULS partilhadas: ", minuscula(rotulo_modo(e$modo)))
      out <- paste(c(c_, p), collapse = " · ")
      if (nzchar(out)) out else NULL
    })

    figura <- function(titulo) {
      e <- escolhas()
      x <- dados_ind()
      q <- quebras_ind(ind, e$anos)
      sub <- subtitulo()
      switch(info$graf,
             piramide = { shiny::req(input$ano_pir); fig_piramide(x, info, e$principal, e$cores, as.integer(input$ano_pir), titulo, sub) },
             coluna = fig_coluna(x, info, e$principal, e$cores, titulo, e$conf, q, sub),
             fig_linha(x, info, e$principal, e$cores, titulo, e$conf, q, sub))
    }

    # Mapa: só para indicadores adimensionais (o separador existe só nesses).
    if (tem_mapa(ind)) {
      # Só com o mapa ou as ULS abertos: os blocos fechados não calculam nada.
      shiny::observe({
        shiny::req(input$vista %in% c("mapa", "uls"))
        x <- dados_seguros()
        shiny::req(x)
        anos <- sort(unique(x$ano[is.finite(x$valor)]), decreasing = TRUE)
        sel <- shiny::isolate(input$ano_mapa)
        if (length(anos) == 0) {
          shiny::updateSelectInput(session, "ano_mapa", choices = character(0))
          return(shiny::updateSelectInput(session, "ano_uls", choices = character(0)))
        }
        shiny::updateSelectInput(session, "ano_mapa", choices = stats::setNames(anos, rotulo_ano(anos, info$janela)),
                                 selected = if (!is.null(sel) && sel %in% anos) sel else anos[1])
        sel_u <- shiny::isolate(input$ano_uls)
        shiny::updateSelectInput(session, "ano_uls", choices = stats::setNames(anos, rotulo_ano(anos, info$janela)),
                                 selected = if (!is.null(sel_u) && sel_u %in% anos) sel_u else anos[1])
      })
    }

    # ULS, região e Continente: as 39 ULS e as linhas de referência.
    linhas_uls <- shiny::reactive({
      e <- escolhas()
      unique(c(if (!e$principal %in% uls_continente()) e$principal, regiao_admin(e$principal), "pt1", "pt"))
    })
    dados_uls <- shiny::reactive({
      shiny::req(input$ano_uls)
      e <- escolhas()
      calcular(ind, unique(c(uls_continente(), linhas_uls())), as.integer(input$ano_uls), e$modo, sexo(), conf = e$conf,
               base2020 = e$base2020 %||% BASE_2020_PADRAO, causa = causa())
    }) |> shiny::bindCache(ind, linhas_uls(), input$ano_uls, escolhas()$modo, sexo(), escolhas()$conf, escolhas()$base2020, causa())
    figura_uls <- function(titulo) {
      e <- escolhas()
      fig_uls(dados_uls(), info, e$principal, e$cores, linhas_uls(), as.integer(input$ano_uls), titulo, e$conf, subtitulo())
    }

    unis_mapa <- shiny::reactive({
      shiny::req(input$nivel)
      unidades_mapa(input$nivel, escolhas()$principal, escolhas()$versao)
    })

    dados_mapa <- shiny::reactive({
      shiny::req(input$ano_mapa)
      e <- escolhas()
      calcular(ind, unis_mapa()$unis, as.integer(input$ano_mapa), e$modo, sexo(), conf = e$conf,
               base2020 = e$base2020 %||% BASE_2020_PADRAO, causa = causa())
    }) |> shiny::bindCache(ind, unis_mapa()$unis, input$ano_mapa, escolhas()$modo, sexo(), escolhas()$conf, escolhas()$base2020, causa())

    figura_mapa <- function(titulo) {
      e <- escolhas()
      fig_mapa(dados_mapa(), info, unis_mapa()$ficheiro, e$principal, as.integer(input$ano_mapa), titulo, subtitulo())
    }

    sinais <- shiny::reactive({
      e <- escolhas()
      x <- dados_ind()
      # Sem intervalos (proporções e índices de estrutura) não há sinais.
      if (info$graf == "piramide" || is.na(e$referencia) || !e$referencia %in% x$uni || !any(is.finite(x$li))) return(NULL)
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
      tabela_descarga(x, info, sinais(), escolhas()$conf, sexo())
    })

    tabela_mapa <- shiny::reactive(tabela_descarga(dados_mapa(), info, NULL, escolhas()$conf, sexo()))

    no_mapa <- shiny::reactive(identical(input$vista, "mapa") && tem_mapa(ind))
    nas_uls <- shiny::reactive(identical(input$vista, "uls") && tem_mapa(ind))
    tabela_uls <- shiny::reactive(tabela_descarga(dados_uls(), info, NULL, escolhas()$conf, sexo()))

    output$graf <- ggiraph::renderGirafe(girafe_pels(figura(titulo = FALSE)))
    output$mapa <- ggiraph::renderGirafe(girafe_pels(figura_mapa(titulo = FALSE), ECRA_LARGURA, MAPA_ECRA))
    output$uls <- ggiraph::renderGirafe(girafe_pels(figura_uls(titulo = FALSE), ECRA_LARGURA, ULS_ECRA))

    output$tab <- reactable::renderReactable({
      x <- dados_ind()
      if (info$graf == "piramide") return(reactable::reactable(tabela(), compact = TRUE, pagination = TRUE, defaultPageSize = 18))
      s <- sinais()
      x$txt <- paste0(formatar(x$valor, info$casas), x$marca %||% "",
                      if (!is.null(s)) ifelse(is.na(s), "", paste0(" ", SINAIS[s])) else "")
      anos <- sort(unique(x$ano[is.finite(x$valor)]), decreasing = TRUE)
      larga <- data.frame(Unidade = nome_uni(unique(x$uni)), check.names = FALSE)
      rot <- rotulo_ano(anos, info$janela)
      for (k in seq_along(anos)) larga[[rot[k]]] <- x$txt[x$ano == anos[k]][match(unique(x$uni), x$uni[x$ano == anos[k]])]
      cols <- stats::setNames(lapply(rot, function(a) reactable::colDef(align = "right", minWidth = if (info$janela > 1) 95 else 70)), rot)
      cols$Unidade <- reactable::colDef(sticky = "left", minWidth = 200)
      reactable::reactable(larga, columns = cols, compact = TRUE, bordered = FALSE, striped = TRUE, pagination = FALSE)
    })

    output$nota <- shiny::renderText({
      e <- escolhas()
      x <- if (info$graf != "piramide") dados_ind()
      partes <- c(
        paste0("Unidade: ", info$unidade, "."),
        if (!info$adim && length(e$comparadores) > 0) "Contagem: sem comparadores.",
        if (!is.na(e$referencia) && info$graf != "piramide" && !is.null(sinais()))
          paste0("Na tabela, ▲ ▼ = face a ", nome_uni(e$referencia), ": acima, abaixo ou sem diferença significativa (IC ",
                 formatC(e$conf * 100, format = "fg"), "%)."),
        if (any(unis() %in% uni_partilhadas())) paste0("ULS partilhadas: ", rotulo_modo(e$modo), "."),
        notas_marca(x),
        notas_sem_valor(x),
        quebras_ind(ind, e$anos)$nota,
        nota_base2020(ind, e$base2020, e$anos)
      )
      paste(partes, collapse = " ")
    })

    descarga_fig <- function(fmt) shiny::downloadHandler(
      filename = function() nome_ficheiro(paste0(ind, sufixo_vista()), escolhas()$principal, fmt),
      content = function(file) {
        if (no_mapa()) { g <- figura_mapa(titulo = TRUE); guardar_figura(g, file, fmt, altura = attr(g, "altura") %||% MAPA_ALTURA) }
        else if (nas_uls()) guardar_figura(figura_uls(titulo = TRUE), file, fmt, altura = ULS_ALTURA)
        else guardar_figura(figura(titulo = TRUE), file, fmt)
      }
    )
    output$png <- descarga_fig("png")
    output$svg <- descarga_fig("svg")
    tab_activa <- function() if (no_mapa()) tabela_mapa() else if (nas_uls()) tabela_uls() else tabela()
    sufixo_vista <- function() if (no_mapa()) "_mapa" else if (nas_uls()) "_uls" else ""
    output$xlsx <- shiny::downloadHandler(
      filename = function() nome_ficheiro(paste0(ind, sufixo_vista()), escolhas()$principal, "xlsx"),
      content = function(file) guardar_xlsx(tab_activa(), notas_descarga(info, c(escolhas(), list(causa = causa())), sexo()), file)
    )
    output$csv <- shiny::downloadHandler(
      filename = function() nome_ficheiro(paste0(ind, sufixo_vista()), escolhas()$principal, "csv"),
      content = function(file) guardar_csv(tab_activa(), file)
    )
  })
}

# Porque falta um valor: uma frase por unidade e motivo, com os anos.
notas_sem_valor <- function(x) {
  if (is.null(x) || is.null(x$razao)) return(NULL)
  r <- x[nzchar(x$razao) & x$razao != "sem dados", , drop = FALSE]
  if (nrow(r) == 0) return(NULL)
  chave <- paste(r$uni, r$razao)
  vapply(split(r, factor(chave, levels = unique(chave))), function(g) {
    paste0("Sem valor para ", nome_uni(g$uni[1]), " em ", anos_texto(g$ano), ": ", g$razao[1], ".")
  }, character(1), USE.NAMES = FALSE)
}

# 1995, 1996, 1997, 2001 -> "1995-1997, 2001"
anos_texto <- function(anos) {
  anos <- sort(unique(anos))
  grupos <- split(anos, cumsum(c(1, diff(anos) != 1)))
  paste(vapply(grupos, function(g) if (length(g) == 1) as.character(g) else paste0(g[1], "-", g[length(g)]), character(1)), collapse = ", ")
}

# Barra do lado esquerdo: local, comparadores, indicadores da página aberta,
# período e metodologia. Devolve um reactive com as escolhas, que todas
# as páginas leem.

TIPOS_PRINCIPAL <- c(
  "Município" = "mun", "ULS" = "uls", "NUTS III" = "n3", "NUTS II" = "n2",
  "Região administrativa" = "rp", "Continente" = "cont", "Portugal" = "pais"
)

tipos_de <- function(tipo, versao) {
  switch(tipo,
         uls = c("uls", "ulsp"),
         n3 = paste0("n3_", versao), n2 = paste0("n2_", versao),
         tipo)
}

opcoes_unidades <- function(tipos) {
  u <- geo_uni()
  u <- u[u$tipo %in% tipos, , drop = FALSE]
  if (length(unique(u$tipo)) == 1) {
    u <- u[order(u$nome), , drop = FALSE]
    return(stats::setNames(u$id, u$nome))
  }
  escolhas_unidades(tipos)
}

opcoes_comparadores <- function(versao) {
  grupo <- function(rotulo, tipos) {
    u <- geo_uni()
    u <- u[u$tipo %in% tipos, , drop = FALSE]
    u <- u[order(match(u$tipo, tipos), u$nome), , drop = FALSE]
    stats::setNames(list(stats::setNames(u$id, u$nome)), rotulo)
  }
  c(
    grupo("Nacionais", c("pais", "cont")),
    grupo("Regionais: NUTS II", paste0("n2_", versao)),
    grupo("Regionais: regiões administrativas", "rp"),
    grupo("Regionais: NUTS III", paste0("n3_", versao)),
    grupo("Locais: ULS", c("uls", "ulsp")),
    grupo("Locais: municípios", "mun")
  )
}

barra_ui <- function(id) {
  ns <- shiny::NS(id)
  caps <- capitulos()
  ind_por_cap <- lapply(caps$cap, function(k) {
    x <- ind_do_cap(k)
    shiny::conditionalPanel(
      sprintf("input.nav == '%s'", k),
      shiny::checkboxGroupInput(
        ns(paste0("ind_", k)), NULL,
        choices = stats::setNames(x$id, paste0(x$nome, ifelse(x$estado == "pronto", "", " ·"))),
        selected = x$id
      ),
      shiny::helpText("· ainda não disponível nesta versão."),
      ns = function(x) x
    )
  })
  bslib::sidebar(
    width = 330, open = "desktop",
    bslib::accordion(
      id = ns("acc"), open = c("Local", "Comparadores", "Indicadores"), multiple = TRUE,
      bslib::accordion_panel(
        "Local", icon = shiny::icon("location-dot"),
        shiny::selectInput(ns("tipo"), "Tipo de unidade", TIPOS_PRINCIPAL, selected = "uls"),
        shiny::selectizeInput(ns("principal"), "Unidade", choices = NULL),
        shiny::uiOutput(ns("partilha"))
      ),
      bslib::accordion_panel(
        "Comparadores", icon = shiny::icon("code-compare"),
        shiny::selectizeInput(ns("comparadores"), NULL, choices = NULL, multiple = TRUE,
                              options = list(maxItems = length(CORES) - 1, placeholder = "Nenhum")),
        shiny::actionLink(ns("sugeridos"), "Repor sugeridos (NUTS II e Portugal)"),
        shiny::selectInput(ns("referencia"), "Referência para a significância", c("Nenhuma" = "")),
        shiny::helpText("Os comparadores aparecem nos indicadores que não dependem do tamanho da unidade (taxas, proporções, índices).")
      ),
      bslib::accordion_panel(
        "Indicadores", icon = shiny::icon("list-check"),
        shiny::conditionalPanel("['A','B','C','D'].indexOf(input.nav) < 0",
                                shiny::helpText("Abra um capítulo (Quem somos?, Como vivemos?...) para escolher os indicadores.")),
        ind_por_cap
      ),
      bslib::accordion_panel(
        "Período", icon = shiny::icon("calendar"),
        shiny::sliderInput(ns("anos"), NULL, min = 1991, max = 2025, value = c(2001, 2025), step = 1, sep = "")
      )
    ),
    shiny::uiOutput(ns("resumo_definicoes")),
    shiny::tags$hr(),
    if (pdf_disponivel()) {
      shiny::tagList(
        shiny::checkboxInput(ns("pdf_resumo"), "Incluir o quadro resumo", value = TRUE),
        shiny::checkboxInput(ns("pdf_mapas"), "Incluir mapas", value = TRUE),
        shiny::div(class = "d-flex gap-2",
                   shiny::downloadButton(ns("pdf"), "PDF", icon = shiny::icon("file-pdf"), class = "btn-outline-secondary flex-fill"),
                   shiny::downloadButton(ns("docx"), "Word", icon = shiny::icon("file-word"), class = "btn-outline-secondary flex-fill")),
        shiny::helpText("O perfil com os capítulos e indicadores escolhidos, com o local, os comparadores e o período desta barra. ",
                        "Demora cerca de meio minuto por capítulo. O Word dá para editar e juntar texto próprio.")
      )
    } else {
      shiny::tagList(
        shiny::actionButton(ns("pdf_off"), "Perfil em PDF ou Word", icon = shiny::icon("file-pdf"), class = "btn-outline-secondary w-100", disabled = NA),
        shiny::helpText("Para gerar o perfil é preciso o Quarto (vem com o RStudio; ou quarto.org).")
      )
    }
  )
}

# Definições (versão NUTS, nível de confiança, base de 2021): num botão da
# barra de cima. O conteúdo do popover fica no documento, escondido, por isso
# os valores existem desde o arranque.
DEFINICOES_PADRAO <- list(versao = "24", conf = "0.95")

definicoes_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::popover(
    shiny::tags$a(href = "#", class = "nav-link", shiny::icon("gear"), " Definições"),
    title = "Definições",
    id = ns("definicoes"), placement = "bottom", options = list(customClass = "pels-definicoes"),
    shiny::radioButtons(ns("versao"), "Versão NUTS", c("2024" = "24", "2013" = "13"), selected = DEFINICOES_PADRAO$versao, inline = TRUE),
    shiny::selectInput(ns("conf"), "Nível de confiança", c("90%" = "0.90", "95%" = "0.95", "99%" = "0.99"), selected = DEFINICOES_PADRAO$conf),
    shiny::radioButtons(ns("base2020"), "População média de 2021", BASES_2020, selected = BASE_2020_PADRAO),
    shiny::helpText(
      "As estimativas de população do INE mudam de série em 2021 (revistas com os Censos 2021). ",
      "As taxas de 2021 dividem pela média do 31/12/2020 e do 31/12/2021, e o 2020 só existe na série anterior.",
      shiny::tags$br(), shiny::tags$b("Revista: "), "o 2020 na base revista, como o INE; a taxa bruta de natalidade de 2021 coincide com a publicada (nos indicadores por idade, a repartição por idades é estimada).",
      shiny::tags$br(), shiny::tags$b("Série anterior: "), "o 2020 antigo; 2021 mistura as duas séries.",
      shiny::tags$br(), shiny::tags$b("Sem valores em 2021: "), "2021 fica em branco (na esperança de vida, os triénios com 2021)."
    ),
    shiny::actionLink(ns("repor_definicoes"), "Repor as predefinições")
  )
}

barra_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    # Unidades do tipo escolhido.
    shiny::observe({
      tipos <- tipos_de(input$tipo, input$versao)
      ops <- opcoes_unidades(tipos)
      sel <- shiny::isolate(input$principal)
      ids <- unlist(ops, use.names = FALSE)
      padrao <- if (input$tipo == "uls" && "ULS Braga" %in% nome_uni(ids)) ids[nome_uni(ids) == "ULS Braga"][1] else ids[[1]]
      shiny::updateSelectizeInput(session, "principal", choices = ops,
                                  selected = if (!is.null(sel) && sel %in% ids) sel else padrao, server = FALSE)
    }) |> shiny::bindEvent(input$tipo, input$versao)

    ops_comp <- shiny::reactive(opcoes_comparadores(input$versao))
    repor <- function() {
      shiny::req(input$principal)
      shiny::updateSelectizeInput(session, "comparadores", choices = ops_comp(),
                                  selected = comparadores_padrao(input$principal, input$versao), server = TRUE)
    }
    shiny::observe(repor()) |> shiny::bindEvent(input$principal, input$versao)
    shiny::observe(repor()) |> shiny::bindEvent(input$sugeridos)

    comparadores <- shiny::reactive(setdiff(input$comparadores %||% character(0), input$principal))

    shiny::observe({
      cs <- comparadores()
      sel <- shiny::isolate(input$referencia)
      # Por omissão, Portugal; sem Portugal, a NUTS II.
      ref_padrao <- c(intersect("pt", cs), cs[tipo_uni(cs) %in% c("n2_24", "n2_13")])[1]
      shiny::updateSelectInput(session, "referencia", choices = c("Nenhuma" = "", stats::setNames(cs, nome_uni(cs))),
                               selected = if (!is.null(sel) && sel %in% cs) sel else (ref_padrao %||% ""))
    })

    # Modo de partilha: só aparece se alguma unidade escolhida é uma ULS que
    # partilha municípios.
    partilhada <- shiny::reactive(any(c(input$principal, comparadores()) %in% uni_partilhadas()))
    partilhadas_escolhidas <- shiny::reactive(intersect(c(input$principal, comparadores()), uni_partilhadas()))
    output$partilha <- shiny::renderUI({
      if (!partilhada()) return(NULL)
      ns <- session$ns
      # No modo "inteiro", os municípios de cada ULS partilhada escolhem-se.
      escolha_mun <- lapply(partilhadas_escolhidas(), function(u) {
        d <- geo_pert()$dico[geo_pert()$uni == u]
        nomes <- geo_mun()$nome[match(d, geo_mun()$dico)]
        sel <- shiny::isolate(input[[paste0("mun_", u)]]) %||% d
        shiny::checkboxGroupInput(ns(paste0("mun_", u)), nome_uni(u), stats::setNames(d, nomes), selected = sel, inline = TRUE)
      })
      shiny::tagList(
        shiny::radioButtons(ns("modo"), "ULS que partilham municípios", MODOS_PARTILHA,
                            selected = shiny::isolate(input$modo) %||% "inteiro"),
        shiny::conditionalPanel(sprintf("input['%s'] == 'inteiro'", ns("modo")),
                                shiny::tags$small(class = "text-muted", "Municípios a incluir:"), escolha_mun),
        shiny::helpText(texto_partilha())
      )
    })
    modo_escolhido <- shiny::reactive({
      if (!partilhada()) return("inteiro")
      base <- input$modo %||% "inteiro"
      excluir <- list()
      for (u in partilhadas_escolhidas()) {
        d <- geo_pert()$dico[geo_pert()$uni == u]
        sel <- input[[paste0("mun_", u)]]
        # Sem nenhum município escolhido, a ULS fica com todos.
        if (!is.null(sel) && length(sel) > 0) excluir[[u]] <- setdiff(d, sel)
      }
      escrever_modo(base, excluir)
    })

    # Cada unidade guarda a sua cor enquanto estiver escolhida: retirar um
    # comparador não pinta os outros de novo.
    slots <- shiny::reactiveVal(character(0))
    shiny::observe({
      cs <- comparadores()
      v <- shiny::isolate(slots())
      v[!v %in% cs] <- NA_character_
      for (n in setdiff(cs, v)) {
        i <- which(is.na(v))[1]
        if (is.na(i)) i <- length(v) + 1L
        v[i] <- n
      }
      slots(v)
    })
    cores <- shiny::reactive({
      v <- slots()
      out <- stats::setNames(CORES[1], input$principal)
      for (i in seq_along(v)) if (!is.na(v[i]) && v[i] != input$principal) out[v[i]] <- CORES[min(i + 1, length(CORES))]
      out
    })

    shiny::observe({
      shiny::updateRadioButtons(session, "versao", selected = DEFINICOES_PADRAO$versao)
      shiny::updateSelectInput(session, "conf", selected = DEFINICOES_PADRAO$conf)
      shiny::updateRadioButtons(session, "base2020", selected = BASE_2020_PADRAO)
    }) |> shiny::bindEvent(input$repor_definicoes)
    # Uma linha na barra lateral com as definições em uso.
    output$resumo_definicoes <- shiny::renderUI({
      shiny::tags$p(class = "small text-muted mt-2 mb-0", shiny::icon("gear"), " ",
                    "NUTS ", if (identical(input$versao, "13")) "2013" else "2024", " · IC ",
                    round(as.numeric(input$conf %||% DEFINICOES_PADRAO$conf) * 100), "% · 2021: ",
                    minuscula(names(BASES_2020)[match(input$base2020 %||% BASE_2020_PADRAO, BASES_2020)]),
                    " (em Definições, em cima)")
    })

    escolhas <- shiny::reactive({
      shiny::req(input$principal)
      list(
        principal = input$principal,
        comparadores = comparadores(),
        referencia = if (nzchar(input$referencia %||% "")) input$referencia else NA_character_,
        modo = modo_escolhido(),
        versao = input$versao,
        anos = seq.int(input$anos[[1]], input$anos[[2]]),
        conf = as.numeric(input$conf),
        base2020 = input$base2020 %||% BASE_2020_PADRAO,
        cores = cores(),
        ind = function(cap) input[[paste0("ind_", cap)]]
      )
    })

    documento <- function(formato, ext) {
      shiny::downloadHandler(
        filename = function() nome_ficheiro("perfil", input$principal, ext),
        content = function(file) {
          e <- escolhas()
          ids <- unlist(lapply(capitulos()$cap, function(k) input[[paste0("ind_", k)]]), use.names = FALSE)
          shiny::withProgress(message = paste("A gerar o", if (ext == "pdf") "PDF" else "Word"), value = 0, {
            perfil_documento(e, ids, file, formato, mapas = isTRUE(input$pdf_mapas), resumo = isTRUE(input$pdf_resumo),
                             progresso = function(i, n, nome) shiny::setProgress(i / (n + 1), detail = nome))
            shiny::setProgress(1, detail = "A compor as páginas")
          })
        }
      )
    }
    output$pdf <- documento("typst", "pdf")
    output$docx <- documento("docx", "docx")

    escolhas
  })
}

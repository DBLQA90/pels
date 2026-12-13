# A aplicação: barra de cima com a estrutura do Perfil Local de Saúde, barra
# do lado esquerdo com as escolhas.

# Âncoras: cada secção e cada bloco de indicador têm um id, para os menus da
# barra de cima e as ligações do resumo levarem lá (pelsIr, em JS_PELS).
id_secao <- function(cap, sec) paste0("sec-", cap, "-", match(sec, unique(ind_do_cap(cap)$sec)))
id_bloco <- function(ind) paste0("ind-", ind)
ir_js <- function(cap, alvo) sprintf("return pelsIr('%s','%s');", cap, alvo)
ligacao_ir <- function(texto, cap, alvo, ...) shiny::tags$a(href = "#", onclick = ir_js(cap, alvo), texto, ...)

pagina_capitulo <- function(cap) {
  x <- ind_do_cap(cap)
  info <- capitulos()[capitulos()$cap == cap, ]
  secs <- unique(x$sec)
  secoes <- lapply(secs, function(s) {
    xs <- x[x$sec == s, , drop = FALSE]
    blocos <- lapply(xs$id, function(i) {
      shiny::conditionalPanel(
        sprintf("(input['barra-ind_%s'] || []).indexOf('%s') > -1", cap, i),
        id = id_bloco(i), class = "pels-ancora",
        bloco_ui(paste0("b_", i), i)
      )
    })
    shiny::tagList(shiny::tags$h4(class = "mt-4 mb-3 pels-ancora", id = id_secao(cap, s), s),
                   bslib::layout_column_wrap(width = "460px", heights_equal = "row", !!!blocos))
  })
  pagina <- bslib::nav_panel(
    "Todo o capítulo", value = cap,
    shiny::div(class = "container-fluid",
               shiny::tags$h2(id = paste0("topo-", cap), class = "pels-ancora", info$nome, shiny::tags$small(class = "text-muted ms-2 fs-5", info$pergunta)),
               shiny::uiOutput(paste0("titulo_", cap)),
               secoes)
  )
  # Na barra de cima, o capítulo é um menu com as suas secções.
  itens <- lapply(secs, function(s) bslib::nav_item(ligacao_ir(s, cap, id_secao(cap, s), class = "dropdown-item")))
  bslib::nav_menu(info$nome, value = paste0("menu_", cap), pagina, "----", !!!itens)
}

pagina_inicio <- function() {
  caps <- capitulos()
  cat_ <- catalogo()
  cartoes <- lapply(seq_len(nrow(caps)), function(i) {
    k <- caps$cap[i]
    n <- table(factor(cat_$estado[cat_$cap == k], levels = names(ESTADOS)))
    bslib::card(
      bslib::card_header(ligacao_ir(caps$nome[i], k, paste0("topo-", k))),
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

# Carregamento visível (rodas nas saídas que estão a calcular e uma barra no
# topo), a função que leva a uma secção ou a um indicador e o estilo do popover
# das definições.
JS_PELS <- "
window.pelsIr = function(cap, alvo) {
  var a = document.querySelector('#nav a[data-value=\"' + cap + '\"]');
  if (!a) return false;
  // Um indicador desmarcado na barra lateral volta a ser mostrado.
  if (alvo.indexOf('ind-') === 0) {
    var cx = document.querySelector('input[name=\"barra-ind_' + cap + '\"][value=\"' + alvo.slice(4) + '\"]');
    if (cx && !cx.checked) cx.click();
  }
  // O bloco só aparece depois de o Shiny reavaliar a condição (pode esperar pelo
  // servidor): tenta de 200 em 200 ms, até 15 s.
  var ir = function(n) {
    var el = document.getElementById(alvo);
    // O painel condicional tem display: contents (sem caixa): usa-se o cartão.
    if (el && getComputedStyle(el).display === 'contents') el = el.firstElementChild;
    if (el && el.offsetParent !== null) { el.scrollIntoView({behavior: 'smooth', block: 'start'}); return; }
    if ((n || 0) < 75) setTimeout(function() { ir((n || 0) + 1); }, 200);
  };
  // Mostrar o separador abre o menu do capítulo: fecha-se depois.
  var fechar = function() {
    document.querySelectorAll('.navbar .dropdown-menu.show').forEach(function(m) {
      var t = m.parentElement.querySelector('.dropdown-toggle');
      if (t) bootstrap.Dropdown.getOrCreateInstance(t).hide();
      m.classList.remove('show');
    });
  };
  if (a.classList.contains('active')) { fechar(); ir(0); return false; }
  a.addEventListener('shown.bs.tab', function() { fechar(); ir(0); }, {once: true});
  bootstrap.Tab.getOrCreateInstance(a).show();
  return false;
};
"

CSS_PELS <- "
.pels-ancora, .pels-ancora > * { scroll-margin-top: 1rem; }
.pels-definicoes { --bs-popover-max-width: 420px; }
.pels-definicoes .popover-body { max-height: 75vh; overflow-y: auto; }
"

cabecalho_pels <- function() {
  shiny::tagList(
    shiny::useBusyIndicators(spinners = TRUE, pulse = TRUE),
    shiny::busyIndicatorOptions(spinner_type = "ring", spinner_color = CORES[[1]], spinner_size = "28px",
                                pulse_background = CORES[[1]]),
    shiny::tags$head(shiny::tags$script(shiny::HTML(JS_PELS)), shiny::tags$style(shiny::HTML(CSS_PELS)))
  )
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
    header = cabecalho_pels(),
    pagina_inicio(),
    !!!lapply(caps$cap, pagina_capitulo),
    pagina_simples("Resumo do perfil", "resumo",
                   shiny::uiOutput("resumo_titulo"),
                   shiny::tags$h4(class = "mt-3 mb-3", "Aspetos a destacar"),
                   shiny::uiOutput("resumo_destaques"),
                   shiny::tags$h4(class = "mt-4 mb-2", "Quadro resumo"),
                   shiny::uiOutput("resumo_legenda"),
                   shiny::uiOutput("resumo_quadro")),
    bslib::nav_spacer(),
    bslib::nav_item(definicoes_ui("barra")),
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
    shiny::div(class = "d-flex gap-3 align-items-center mb-2",
               shiny::downloadButton("ficha_dsia", "Fichas no modelo da DSIA (Excel)", icon = shiny::icon("file-excel"),
                                     class = "btn-outline-secondary btn-sm"),
               shiny::tags$small(class = "text-muted", "Abra um indicador (▸) para ver a ficha completa.")),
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
                  `Definição` = x$definicao, Fonte = x$fonte, `Quebras de série` = unname(qs),
                  Estado = unname(ESTADOS[x$estado]), check.names = FALSE)
  # A ficha completa (campos do modelo da DSIA) ao abrir a linha.
  d <- ficha_dsia()
  mostrar <- setdiff(names(d), c("ID do indicador", "Indicador", "Conceito / Definição", "Unidade de medida", "Fonte / Sistema de Informação"))
  detalhe <- function(i) {
    r <- d[i, mostrar]
    r <- r[, vapply(r, function(v) nzchar(v), logical(1)), drop = FALSE]
    shiny::tags$dl(class = "row small px-4 py-2 mb-0", style = "max-width: 64rem; white-space: normal",
                   lapply(names(r), function(n) shiny::tagList(shiny::tags$dt(class = "col-sm-3 fw-normal text-muted", n),
                                                               shiny::tags$dd(class = "col-sm-9 mb-1", r[[n]]))))
  }
  reactable::reactable(t, groupBy = "Capítulo", searchable = TRUE, compact = TRUE, pagination = FALSE, details = detalhe,
                       language = reactable::reactableLang(searchPlaceholder = "Procurar"),
                       columns = list(`Capítulo` = reactable::colDef(minWidth = 200), `Secção` = reactable::colDef(minWidth = 170), `Definição` = reactable::colDef(minWidth = 320),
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
  output$ficha_dsia <- shiny::downloadHandler(
    filename = function() "pels-fichas-indicadores-dsia.xlsx",
    content = function(file) guardar_ficha_dsia(file)
  )
}

#' Abre a aplicação.
pels_app <- function(...) {
  shiny::shinyApp(pels_ui(), pels_server, ...)
}

# As figuras constroem-se sem avisos com os nomes mais longos e o máximo de
# comparadores, e cabem no tamanho de exportação.

test_that("figuras com nomes longos e sete comparadores", {
  u <- geo_uni()
  id <- function(n) u$id[u$nome == n][1]
  principal <- id("ULS Póvoa de Varzim/Vila do Conde")
  comp <- c(id("ULS Lisboa Ocidental + Loures/Odivelas + Santa Maria + São José"), id("Região Autónoma dos Açores"),
            "n2_24_11", "rp3", "pt1", "pt", id("ULS Trás-os-Montes e Alto Douro"))
  unis <- c(principal, comp)
  cores <- stats::setNames(CORES[seq_along(unis)], unis)
  g1 <- fig_linha(calcular("tbn", unis, 2000:2025), ind_info("tbn"), principal, cores)
  g2 <- fig_coluna(calcular("var_censo", unis, c(2001, 2011, 2021)), ind_info("var_censo"), principal, cores)
  g3 <- fig_piramide(piramide(c(principal, "pt"), 2025), ind_info("piramide"), principal, cores, 2025)
  for (g in list(g1, g2, g3)) {
    expect_no_warning(ggplot2::ggplot_build(g))
    f <- tempfile(fileext = ".png")
    expect_no_warning(guardar_figura(g, f, "png"))
    expect_gt(file.size(f), 10000)
  }
})

test_that("exportação de tabelas", {
  x <- calcular("tbn", c("u01", "pt"), 2020:2024)
  t <- tabela_descarga(x, ind_info("tbn"), conf = 0.9)
  expect_true(all(c("IC 90% inf.", "IC 90% sup.") %in% names(t)))
  f <- tempfile(fileext = ".xlsx")
  guardar_xlsx(t, notas_descarga(ind_info("tbn"), list(principal = "u01", comparadores = "pt", modo = "inteiro", versao = "24",
                                                         anos = 2020:2024, conf = 0.9)), f)
  expect_true(file.exists(f))
  expect_equal(openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(f)), c(Dados = "Dados", Notas = "Notas"))
})

test_that("quebras de série nos gráficos e nas notas", {
  q <- quebras_ind("tbn", 2010:2025)
  expect_equal(q$ano, c(2014L, 2021L))
  expect_equal(nrow(quebras_ind("tbn", 2015:2020)), 0L)
  expect_equal(nrow(quebras_ind("nados", 2010:2025)), 0L)
  g <- fig_linha(calcular("tbn", "pt", 2010:2025), ind_info("tbn"), "pt", c(pt = CORES[1]), quebras = q)
  expect_match(g$labels$caption, "quebra de série")
})

test_that("esperança de vida por sexo e etiqueta do intervalo", {
  x <- calcular("ev", c("pt", "n2_24_11"), 2020:2022, sexo = "M", conf = 0.99)
  expect_true(all(x$valor[x$uni == "pt"] > 80))
  t <- tabela_descarga(x, ind_info("ev"), conf = 0.99, sexo = "M")
  expect_true(all(t$Sexo == "Mulheres"))
  expect_true("IC 99% inf." %in% names(t))
})

test_that("mapas em todos os níveis", {
  info <- ind_info("pct_65_mais")
  for (nivel in NIVEIS_MAPA) {
    mu <- unidades_mapa(nivel, "u05", "24")
    v <- calcular("pct_65_mais", mu$unis, 2023L)
    expect_true(all(is.finite(v$valor)), info = nivel)
    g <- fig_mapa(v, info, mu$ficheiro, "u05", 2023L)
    f <- tempfile(fileext = ".png")
    expect_no_warning(guardar_figura(g, f, "png", altura = attr(g, "altura")))
    expect_gt(file.size(f), 10000)
  }
  # Unidades sem polígono próprio contornam os seus municípios.
  expect_gt(nrow(contorno_principal("rp3")), 0)
  expect_null(contorno_principal("pt"))
})

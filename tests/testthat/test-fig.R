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
  t <- tabela_descarga(x, ind_info("tbn"))
  f <- tempfile(fileext = ".xlsx")
  guardar_xlsx(t, notas_descarga(ind_info("tbn"), list(principal = "u01", comparadores = "pt", modo = "inteiro", versao = "24")), f)
  expect_true(file.exists(f))
  expect_equal(openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(f)), c(Dados = "Dados", Notas = "Notas"))
})

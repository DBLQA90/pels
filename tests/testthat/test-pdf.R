# O perfil em PDF: o .qmd escreve-se sempre; o PDF só onde há Quarto.

escolhas_teste <- function() {
  list(principal = "u05", comparadores = c("n2_24_11", "pt"), referencia = "n2_24_11", modo = "inteiro",
       versao = "24", anos = 2015:2025, conf = 0.95,
       cores = c(u05 = CORES[1], n2_24_11 = CORES[2], pt = CORES[3]))
}

test_that("o perfil escreve-se em markdown com as figuras", {
  pasta <- tempfile("perfil_")
  on.exit(unlink(pasta, recursive = TRUE))
  qmd <- escrever_perfil(escolhas_teste(), c("tbn", "pop", "piramide", "isf_inexistente"), pasta)
  txt <- readLines(qmd, encoding = "UTF-8")
  expect_true(any(grepl("^# Quem somos", txt)))
  expect_true(file.exists(file.path(pasta, "tbn.png")))
  expect_true(file.exists(file.path(pasta, "tbn_mapa.png")))
  expect_false(file.exists(file.path(pasta, "pop_mapa.png")))
  expect_true(any(grepl("IC|significativamente", txt)))
})

test_that("sem mapas, o perfil não os desenha", {
  pasta <- tempfile("perfil_")
  on.exit(unlink(pasta, recursive = TRUE))
  escrever_perfil(escolhas_teste(), "tbn", pasta, mapas = FALSE)
  expect_true(file.exists(file.path(pasta, "tbn.png")))
  expect_false(file.exists(file.path(pasta, "tbn_mapa.png")))
})

test_that("o perfil gera um PDF", {
  skip_if(is.null(quarto_bin()), "sem Quarto")
  skip_on_cran()
  f <- tempfile(fileext = ".pdf")
  perfil_pdf(escolhas_teste(), c("tbn", "isf"), f)
  expect_true(file.exists(f))
  expect_identical(readBin(f, "raw", 4), charToRaw("%PDF"))
})

test_that("o perfil gera um Word, com o quadro resumo em PNG", {
  skip_if(is.null(quarto_bin()), "sem Quarto")
  skip_on_cran()
  pasta <- tempfile("perfil_")
  on.exit(unlink(pasta, recursive = TRUE))
  qmd <- escrever_perfil(escolhas_teste(), c("tbn", "isf", "tbm"), pasta, formato = "docx")
  txt <- readLines(qmd, encoding = "UTF-8")
  expect_true(any(grepl("^  docx:", txt)))
  expect_true(length(list.files(file.path(pasta, "spine"), "\\.png$")) > 0)
  expect_length(list.files(file.path(pasta, "spine"), "\\.svg$"), 0)
  f <- tempfile(fileext = ".docx")
  perfil_docx(escolhas_teste(), c("tbn", "isf"), f)
  expect_identical(readBin(f, "raw", 2), charToRaw("PK"))
})

test_that("o spine chart em PNG tem a mesma geometria do SVG", {
  l <- data.frame(uls_min = 1, uls_max = 9, uls_q1 = 3, uls_q3 = 6, valor = 7, ref = 5, polaridade = "menor_melhor",
                  estado = "pior", casas = 1, uls_baixa = "u01", uls_alta = "u02")
  g <- spine_geom(l, 160, 20)
  # Menos é melhor: o mínimo fica à direita.
  expect_gt(g$faixas$x[1] + g$faixas$w[1], 150)
  expect_lt(g$ponto$x, 80)
  f <- tempfile(fileext = ".png")
  expect_true(spine_png(l, f))
  skip_if_not_installed("png")
  expect_identical(dim(png::readPNG(f))[1:2], c(80L, 640L))
})

test_that("o quadro resumo no PDF aguenta indicadores sem ULS para comparar", {
  # Portugal: o ano mais recente da TBM só existe a nível nacional (óbitos semanais).
  pasta <- tempfile("perfil_")
  on.exit(unlink(pasta, recursive = TRUE))
  e <- list(principal = "pt", comparadores = "pt1", referencia = "pt1", modo = "inteiro", versao = "24",
            anos = 2015:2025, conf = 0.95, cores = c(pt = CORES[1], pt1 = CORES[2]))
  qmd <- escrever_perfil(e, c("tbm", "tbn"), pasta)
  svg <- list.files(file.path(pasta, "spine"), "\\.svg$", full.names = TRUE)
  expect_true(all(file.size(svg) > 0))
})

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

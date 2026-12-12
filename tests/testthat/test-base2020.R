# População média de 2021 na quebra de série: as três escolhas.

test_that("revista reproduz a taxa bruta de natalidade de 2021 publicada pelo INE", {
  ref <- utils::read.csv(test_path("ref", "ine.csv"), colClasses = c(dico = "character"))
  r <- ref[ref$id == "tbn" & ref$ano == 2021, ]
  x <- calcular("tbn", paste0("m", r$dico), 2021, base2020 = "revista")
  d <- x$valor - r$valor[match(x$uni, paste0("m", r$dico))]
  expect_true(all(abs(d) <= 0.05 + 1e-9))
  ant <- calcular("tbn", paste0("m", r$dico), 2021, base2020 = "anterior")
  expect_gt(sum(abs(ant$valor - r$valor[match(ant$uni, paste0("m", r$dico))]) > 0.05 + 1e-9), 100)
})

test_that("as escolhas só mudam 2021 (e os triénios da esperança de vida com 2021)", {
  unis <- c("pt", "u01", "m0105")
  for (id in c("tbn", "isf")) {
    v <- lapply(BASES_2020, function(b) calcular(id, unis, 2019:2023, base2020 = b))
    fora <- v[[1]]$ano != 2021
    expect_equal(v$`Série anterior`$valor[fora], v[[1]]$valor[fora])
    expect_equal(v[[3]]$valor[fora], v[[1]]$valor[fora])
    expect_true(all(is.na(v[[3]]$valor[!fora])))
    expect_true(all(nzchar(v[[3]]$razao[!fora])))
    expect_false(any(v[[1]]$valor[!fora] == v[[2]]$valor[!fora]))
  }
  e <- calcular("ev", "pt", 2020:2024, base2020 = "quebra")
  expect_equal(is.na(e$valor), e$ano %in% 2021:2023)
  r <- calcular("ev", "pt", 2020:2024, base2020 = "revista")
  a <- calcular("ev", "pt", 2020:2024, base2020 = "anterior")
  expect_equal(r$valor[r$ano %in% c(2020, 2024)], a$valor[a$ano %in% c(2020, 2024)])
})

test_that("os indicadores de stock não dependem da escolha", {
  a <- calcular("pct_65_mais", c("pt", "u01"), 2020:2022, base2020 = "revista")
  b <- calcular("pct_65_mais", c("pt", "u01"), 2020:2022, base2020 = "quebra")
  expect_equal(a$valor, b$valor)
})

test_that("nota da escolha só onde se aplica", {
  expect_null(nota_base2020("pct_65_mais", "revista", 2015:2024))
  expect_null(nota_base2020("tbn", "revista", 2001:2020))
  expect_match(nota_base2020("tbn", "quebra", 2015:2024), "Sem valores em 2021")
  expect_match(nota_base2020("ev", "anterior", 2022:2024), "série anterior")
})

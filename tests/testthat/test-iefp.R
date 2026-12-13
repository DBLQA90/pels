# Desemprego registado no IEFP (pipe/iefp.R).

test_that("o desemprego registado só tem valor nas unidades do Continente", {
  skip_if_not(file.exists(file.path(pasta_dados(), "iefp.parquet")), "sem iefp.parquet")
  x <- calcular("desemp", c("pt1", "pt", "u13", "n2_24_30"), 2024)
  expect_true(all(is.finite(x$valor[x$uni %in% c("pt1", "u13")])))
  expect_true(all(is.na(x$valor[x$uni %in% c("pt", "n2_24_30")])))
  expect_true(all(x$razao[x$uni %in% c("pt", "n2_24_30")] == RAZAO_SO_CONTINENTE))
  # Plausível: entre 1% e 15% da população com 15 e mais anos.
  expect_true(all(x$valor[x$uni %in% c("pt1", "u13")] > 10 & x$valor[x$uni %in% c("pt1", "u13")] < 150))
})

test_that("homens e mulheres somam o total; o Continente é a linha do IEFP", {
  skip_if_not(file.exists(file.path(pasta_dados(), "iefp.parquet")), "sem iefp.parquet")
  a <- calcular("desemp", c("pt1", "u13"), 2024)
  h <- calcular("desemp", c("pt1", "u13"), 2024, sexo = "H")
  m <- calcular("desemp", c("pt1", "u13"), 2024, sexo = "M")
  expect_equal(h$num + m$num, a$num)
  d <- dados("iefp")
  mun <- d[d$ano == 2024 & d$geo != "pt1", ]
  expect_equal(sum(mun$desemp), sum(d$desemp[d$ano == 2024 & d$geo == "pt1"]), tolerance = 1e-6)
  expect_true(all(d$meses >= 11))
})

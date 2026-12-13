# Capítulo D: óbitos, mortalidade geral, infantil e perinatal.

test_that("os óbitos das NUTS II somam Portugal; a taxa bruta é óbitos / população média", {
  n2 <- geo_uni()$id[geo_uni()$tipo == "n2_24"]
  for (a in c(2005, 2015, 2023)) {
    o <- calcular("obitos", c(n2, "pt"), a)
    expect_equal(sum(o$valor[o$uni != "pt"]), o$valor[o$uni == "pt"], tolerance = 0.002)
  }
  t <- calcular("tbm", c("pt", "u01"), 2019)
  expect_equal(t$valor, t$num / t$den * 1000)
  expect_true(all(t$li < t$valor & t$valor < t$ls))
})

test_that("a mortalidade infantil é a soma da neonatal e da pós-neonatal", {
  unis <- c("pt", "u01", "m0105", "n2_24_11")
  anos <- c(1998, 2005, 2013, 2024)
  mi <- calcular("mi", unis, anos)
  neo <- calcular("mi_neo", unis, anos)
  pos <- calcular("mi_pos", unis, anos)
  expect_equal(mi$valor, neo$valor + pos$valor, tolerance = 1e-9)
  expect_true(all(calcular("mi_neop", unis, anos)$valor <= neo$valor + 1e-12))
})

test_that("perinatal = fetal tardia + neonatal precoce, no denominador dos nascimentos", {
  x <- calcular("m_perinatal", c("pt", "u01"), 2010:2012)
  f <- calcular("mf_tardia", c("pt", "u01"), 2010:2012)
  np <- calcular("mi_neop", c("pt", "u01"), 2010:2012)
  expect_equal(x$den, f$den)
  expect_equal(x$num, f$num + np$num)
  expect_equal(x$den - f$num, np$den)
})

test_that("pré-termo e baixo peso: proporções com intervalo binomial", {
  for (id in c("preterm", "baixo_peso")) {
    x <- calcular(id, c("pt", "u01", "m0105"), c(2000, 2024))
    expect_true(all(x$valor > 3 & x$valor < 15))
    expect_true(all(x$li <= x$valor & x$valor <= x$ls))
    expect_equal(x$valor, x$num / x$den * 100)
  }
})

test_that("Odivelas não tem valores antes de 1999 (registada em Loures)", {
  x <- calcular("tbm", "m1116", 1996:1999)
  expect_true(all(is.na(x$valor[x$ano <= 1998])))
  expect_true(all(nzchar(x$razao[x$ano <= 1998])))
  expect_true(is.finite(x$valor[x$ano == 1999]))
  m <- calcular("mi", "m1116", 2000:2001)
  expect_equal(is.na(m$valor), c(TRUE, FALSE))
})

test_that("o ano dos óbitos semanais só existe para unidades feitas de NUTS II", {
  ult <- max(dados("obit")$ano)
  x <- calcular("obitos", c("pt", "n2_24_11", "m0105"), ult)
  expect_true(all(is.finite(x$valor[x$uni %in% c("pt", "n2_24_11")])))
  expect_true(is.na(x$valor[x$uni == "m0105"]))
})

test_that("as taxas padronizadas < 65 e 65+ recompõem a de todas as idades", {
  a <- calcular("tmp65", c("pt", "u13"), 2023)
  b <- calcular("tmp65m", c("pt", "u13"), 2023)
  t <- calcular("tmp", c("pt", "u13"), 2023)
  g <- EV_IDADES < 65
  expect_equal((a$valor * sum(ESP2013[g]) + b$valor * sum(ESP2013[!g])) / sum(ESP2013), t$valor)
  expect_true(all(a$valor < t$valor & b$valor > t$valor))
})

test_that("o risco de morrer antes dos 5 anos é plausível e maior do que a mortalidade infantil", {
  q <- calcular("q5", "pt", c(2010, 2023))
  mi <- calcular("mi", "pt", c(2010, 2023))
  expect_true(all(q$valor > mi$valor & q$valor < mi$valor + 2))
  expect_true(all(q$li < q$valor & q$valor < q$ls))
  expect_equal(calcular("q5", "u13", 2025)$razao, "sem dados")
})

test_that("as taxas por causa aplicam a regra dos pares antes de 1999", {
  x <- calcular("tmp", c("m1116", "m1107", "u23"), c(2000, 2001))
  expect_true(all(is.na(x$valor[x$uni != "u23" & x$ano == 2000])))
  expect_true(all(x$razao[x$uni != "u23" & x$ano == 2000] == RAZAO_PARES))
  expect_true(all(is.finite(x$valor[x$uni == "u23" | x$ano == 2001])))
})

test_that("a população média não depende de os anos pedidos serem seguidos", {
  a <- calcular("tbn", c("pt", "u13"), c(2013, 2024))
  b <- rbind(calcular("tbn", c("pt", "u13"), 2013), calcular("tbn", c("pt", "u13"), 2024))
  expect_equal(a$valor[order(a$uni, a$ano)], b$valor[order(b$uni, b$ano)])
})

test_that("as causas relacionadas com o tabaco e o álcool existem na lista sucinta", {
  expect_true(all(unlist(RELACIONADAS) %in% causas()$causa))
  expect_identical(unname(IND_RELACIONADAS), names(RELACIONADAS))
  expect_true(all(names(IND_RELACIONADAS) %in% catalogo()$id))
})

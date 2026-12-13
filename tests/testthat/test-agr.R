# agregar(): a soma por grupos dá o total, os anos sem dados ficam NA, Portugal
# usa a linha publicada, e as linhas de um ano são as da tabela.

test_that("a soma por idade e sexo dá o total, nos dois modos", {
  unis <- c("u13", "u21", "u32", "n2_24_11", "pt")
  for (modo in c("inteiro", "freguesias", "inteiro;u21=1106")) {
    tot <- agregar("pop", unis, 2019:2021, modo, function(d) base_banda(d$idade))
    por <- agregar("pop", unis, 2019:2021, modo, function(d) base_banda(d$idade), por = c("sexo", "idade"))
    s <- stats::aggregate(v ~ uni + ano, por, sum)
    m <- merge(tot, s, by = c("uni", "ano"))
    expect_equal(nrow(m), length(unis) * 3)
    expect_equal(m$v.x, m$v.y, tolerance = 1e-9)
  }
})

test_that("anos pedidos sem dados ficam NA, por unidade e grupo", {
  x <- agregar("pop", c("u13", "pt"), c(1800L, 2020L), "inteiro", "total", por = "sexo")
  expect_equal(nrow(x), 2 * 2 * 2)
  expect_true(all(is.na(x$v[x$ano == 1800L])))
  expect_true(all(is.finite(x$v[x$ano == 2020L])))
  expect_identical(x$uni, rep(c("u13", "pt"), each = 4))
})

test_that("Portugal é a linha publicada e as linhas de um ano são as da tabela", {
  d <- dados("pop")
  x <- agregar("pop", "pt", 2020L, "inteiro", "total")
  expect_equal(x$v, sum(d$pop[d$ano == 2020L & d$geo == "pt"]))
  a <- linhas_anos(d, c(2020L, 2015L), "pop")
  b <- d[d$ano %in% c(2015L, 2020L), , drop = FALSE]
  rownames(b) <- NULL
  expect_identical(a, b)
})

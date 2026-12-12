# Cuidados de saúde primários (SNS, por ULS).

test_that("só as uniões exatas de ULS têm valor", {
  expect_equal(uls_da_unidade("u13"), "u13")
  expect_equal(uls_da_unidade("u32"), "u32")  # partilha Lisboa com outras ULS
  expect_setequal(uls_da_unidade("ug1"), c("u21", "u23", "u32", "u35"))
  expect_length(uls_da_unidade("pt"), 0)       # as regiões autónomas não têm ULS
  expect_length(uls_da_unidade("m1106"), 0)    # Lisboa: partilhada por várias ULS
  expect_length(uls_da_unidade("pt1"), 39)
  x <- calcular("sem_mdf", c("u13", "pt", "m0105"), 2025)
  expect_true(is.finite(x$valor[x$uni == "u13"]))
  expect_true(all(is.na(x$valor[x$uni != "u13"])))
  expect_true(all(nzchar(x$razao[x$uni != "u13"])))
})

test_that("o grupo é a soma das suas ULS, não a média", {
  g <- calcular("rastreio_mama", "ug1", 2025)
  p <- calcular("rastreio_mama", c("u21", "u23", "u32", "u35"), 2025)
  expect_equal(g$num, sum(p$num)); expect_equal(g$den, sum(p$den))
  expect_equal(g$valor, sum(p$num) / sum(p$den) * 100)
})

test_that("rastreios só em dezembro; stock no último mês do ano em curso, marcado", {
  ult <- max(dados("csp")$ano)
  r <- calcular("rastreio_ccr", "pt1", ult)
  meses <- dados("csp"); meses <- meses[meses$ano == ult & meses$medida == "ccr_n", "mes"]
  if (max(meses) < 12) expect_true(is.na(r$valor))
  s <- calcular("sem_mdf", "pt1", ult)
  expect_true(is.finite(s$valor))
  im <- dados("csp"); im <- im[im$ano == ult & im$medida == "inscritos", "mes"]
  expect_equal(s$marca, if (max(im) < 12) "†" else "")
  expect_true(all(calcular("sem_mdf", "pt1", 2024:2025)$marca == ""))
})

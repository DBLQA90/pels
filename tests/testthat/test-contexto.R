# Contexto socioeconómico (capítulo B): razões de somas de componentes do INE.

ctx_ano <- function(medida) max(dados("contexto")$ano[dados("contexto")$medida == medida])

test_that("poder de compra: Portugal = 100 e o município é o índice publicado", {
  a <- ctx_ano("pc_quota")
  x <- calcular("poder_compra", c("pt", "m0105", "u13", "pt1"), a)
  expect_equal(x$valor[x$uni == "pt"], 100, tolerance = 1e-6)
  expect_true(all(x$valor > 40 & x$valor < 250, na.rm = TRUE))
  # Um agregado fica entre os seus municípios.
  mem <- geo_pert()$dico[geo_pert()$uni == "u13"]
  m <- calcular("poder_compra", paste0("m", mem), a)
  v <- x$valor[x$uni == "u13"]
  expect_true(v >= min(m$valor) && v <= max(m$valor))
})

test_that("setores e níveis de escolaridade somam 100", {
  a <- ctx_ano("emp_total")
  s <- vapply(SETORES, function(k) calcular("emp_sector", "u13", a, causa = k)$valor, numeric(1))
  expect_equal(sum(s), 100, tolerance = 0.5)
  a <- ctx_ano("esc_total")
  e <- vapply(NIVEIS_ESC, function(k) calcular("escolaridade", c("pt", "u13"), a, causa = k)$valor, numeric(2))
  expect_equal(unname(rowSums(e)), c(100, 100), tolerance = 1e-6)
})

test_that("uma unidade com um município não publicado fica sem valor, com motivo", {
  d <- dados("contexto")
  mun <- geo_mun()$dico
  for (med in c("res_total", "pens", "emp_total")) {
    for (a in sort(unique(d$ano[d$medida == med]))) {
      falta <- setdiff(mun, d$geo[d$medida == med & d$ano == a])
      falta <- setdiff(falta, c("1116", "1318", "0314"))
      if (length(falta) == 0) next
      id <- c(res_total = "residuos", pens = "pens", emp_total = "ganho")[[med]]
      x <- calcular(id, paste0("m", falta[1]), a)
      expect_true(is.na(x$valor))
      expect_match(x$razao, "não publicou")
      break
    }
  }
})

test_that("ordem de grandeza em Portugal", {
  v <- function(id, med) calcular(id, "pt", ctx_ano(med))$valor
  expect_true(v("rsi", "rsi") > 5 && v("rsi", "rsi") < 60)
  expect_true(v("pens", "pens") > 250 && v("pens", "pens") < 500)
  expect_true(v("pens_media", "pens") > 3000 && v("pens_media", "pens") < 15000)
  expect_true(v("residuos", "res_total") > 350 && v("residuos", "res_total") < 650)
  expect_true(v("ganho", "ganho_valor") > 800 && v("ganho", "ganho_valor") < 2500)
  expect_true(v("analfab", "analf") > 1 && v("analfab", "analf") < 15)
})

test_that("nascimentos em idades de risco", {
  x <- calcular("nasc_menor20", "pt", 2023)
  y <- calcular("nasc_35mais", "pt", 2023)
  expect_true(x$valor > 1 && x$valor < 4)
  expect_true(y$valor > 25 && y$valor < 45)
  expect_equal(x$den, y$den)
})

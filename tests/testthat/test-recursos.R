# Recursos de saúde e ambiente (INE): farmácias, camas, água segura.

test_that("contagens: a unidade é a soma dos municípios; Portugal é o publicado", {
  r <- dados("recursos")
  a <- max(r$ano[r$medida == "farmacias"])
  mem <- geo_pert()$dico[geo_pert()$uni == "u13"]
  x <- calcular("farmacias", c("u13", paste0("m", mem), "pt"), a)
  expect_equal(x$num[x$uni == "u13"], sum(x$num[x$uni != "u13" & x$uni != "pt"]))
  expect_equal(x$num[x$uni == "pt"], r$valor[r$medida == "farmacias" & r$geo == "pt" & r$ano == a])
  expect_true(all(x$valor > 0 & x$valor < 20))
  y <- calcular("camas", "pt", max(r$ano[r$medida == "camas"]))
  expect_true(y$valor > 2 && y$valor < 6)
})

test_that("água segura: o município é o publicado; o agregado fica entre os seus municípios", {
  r <- dados("recursos")
  a <- max(r$ano[r$medida == "agua_x"])
  w <- r[r$ano == a, ]
  pct <- function(g) w$valor[w$medida == "agua_x" & w$geo == g] / w$valor[w$medida == "agua_pop" & w$geo == g]
  expect_equal(calcular("agua_segura", "m0105", a)$valor, pct("0105"))
  expect_equal(calcular("agua_segura", "pt", a)$valor, pct("pt"))
  mem <- geo_pert()$dico[geo_pert()$uni == "u13"]
  v <- calcular("agua_segura", c("u13", paste0("m", mem)), a)
  expect_true(v$valor[1] >= min(v$valor[-1], na.rm = TRUE) - 1e-9 && v$valor[1] <= max(v$valor[-1], na.rm = TRUE) + 1e-9)
  expect_true(all(is.na(v$num) & is.na(v$den)))
})

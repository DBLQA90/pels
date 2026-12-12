test_that("308 municípios, cada um numa só região de cada nível", {
  m <- geo_mun()
  expect_equal(nrow(m), 308)
  expect_false(anyDuplicated(m$dico) > 0)
  p <- geo_pert()
  for (tipo in c("n2_24", "n3_24", "n2_13", "n3_13")) {
    ids <- geo_uni()$id[geo_uni()$tipo == tipo]
    conta <- table(factor(p$dico[p$uni %in% ids], levels = m$dico))
    expect_true(all(conta == 1), label = tipo)
  }
})

test_that("ULS por freguesias somam o Continente; inteiras sobrepõem-se só nas partilhadas", {
  u <- geo_uni()
  uls <- u$id[u$tipo %in% c("uls", "ulsp")]
  for (ano in c(2013L, 2024L)) {
    fr <- calcular("pop", c(uls, "pt1"), ano, modo = "freguesias")
    expect_equal(sum(fr$valor[fr$uni != "pt1"]), fr$valor[fr$uni == "pt1"], tolerance = 1e-9)
    nt <- calcular("pop", c(uls, "pt1"), ano, modo = "inteiro")
    expect_gt(sum(nt$valor[nt$uni != "pt1"]), nt$valor[nt$uni == "pt1"])
  }
  # Os pesos de cada município partilhado somam 1 em cada base.
  w <- dados("pesos")
  s <- stats::aggregate(peso ~ dico + base + ano, data = transform(w, ano = ifelse(is.na(ano), 0L, ano)), FUN = sum)
  expect_equal(s$peso, rep(1, nrow(s)), tolerance = 1e-9)
})

test_that("regiões-plano: LVT são três NUTS II 2024", {
  m <- geo_mun()
  expect_setequal(unique(m$n2_24_nome[m$rp %in% "rp3"]), c("Grande Lisboa", "Península de Setúbal", "Oeste e Vale do Tejo"))
  expect_true(all(is.na(m$rp[m$n1 != "pt1"])))
})

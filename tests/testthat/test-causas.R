# Óbitos por causa (INE 0008206, lista sucinta europeia): cobertura, coerência
# com os óbitos totais e aditividade das taxas padronizadas.

test_that("as 65 causas estão lá; os capítulos têm todos os anos", {
  anos <- anos_causa()
  expect_gte(length(anos), 20L)
  # Só se guardam as células com óbitos: uma causa rara (03, 56) pode não ter
  # nenhum num ano.
  for (k in causas()$causa) {
    d <- dados_causa(k)
    expect_gt(nrow(d), 0)
    expect_true(all(unique(d$ano) %in% anos), info = k)
  }
  for (k in CAUSAS_CAPITULOS) expect_true(all(anos %in% unique(dados_causa(k)$ano)), info = k)
})

test_that("os capítulos somam os óbitos totais de Portugal (até 2019; depois falta a COVID-19)", {
  o <- dados("obit")
  o <- o[o$geo == "pt" & o$sexo %in% c("H", "M"), ]
  tot <- tapply(o$obitos, o$ano, sum)
  cap <- Reduce(`+`, lapply(CAUSAS_CAPITULOS, function(k) {
    d <- dados_causa(k)
    d <- d[d$geo == "pt", ]
    tapply(d$obitos, factor(d$ano, levels = anos_causa()), sum)
  }))
  a <- as.character(anos_causa())
  r <- cap[a] / tot[a]
  expect_true(all(abs(r[as.integer(a) <= 2019L] - 1) < 0.001))
  # Desde 2020 a COVID-19 (U07, fora dos capítulos) fica em "Outras causas".
  expect_true(all(r[as.integer(a) >= 2020L] <= 1))
})

test_that("os municípios somam Portugal", {
  d <- dados_causa("06")
  a <- max(anos_causa())
  expect_equal(sum(d$obitos[d$ano == a & grepl("^[0-9]{4}$", d$geo)]), sum(d$obitos[d$ano == a & d$geo == "pt"]))
})

test_that("tabaco e álcool < 65 são a soma das taxas das suas causas", {
  unis <- c("pt", "u13")
  for (g in names(IND_RELACIONADAS)) {
    x <- calcular(g, unis, 2023L)
    s <- Reduce(`+`, lapply(RELACIONADAS[[IND_RELACIONADAS[[g]]]], function(k) calcular("tmp65", unis, 2023L, causa = k)$valor))
    expect_equal(x$valor, s, tolerance = 1e-9, info = g)
    expect_true(all(x$li < x$valor & x$valor < x$ls))
  }
})

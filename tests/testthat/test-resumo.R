# Resumo do perfil: quadro resumo e aspetos a destacar.

e_teste <- list(principal = "u13", comparadores = c("n2_24_11", "pt1"), referencia = "n2_24_11", modo = "inteiro",
                versao = "24", anos = 2015:2025, conf = 0.95, base2020 = "revista")

test_that("o estado segue a polaridade", {
  expect_equal(estado_resumo(c("sup", "inf", "sem", NA), "maior_melhor"), c("melhor", "pior", "semelhante", "nao"))
  expect_equal(estado_resumo(c("sup", "inf"), "menor_melhor"), c("pior", "melhor"))
  expect_equal(estado_resumo(c("sup", "inf"), "neutra"), c("acima", "abaixo"))
})

test_that("o quadro traz o local, os comparadores e a distribuição das ULS", {
  q <- quadro_resumo(e_teste, c("tbn", "ind_env", "baixo_peso", "sem_mdf"))
  # Pela ordem das páginas (capítulo, secção), não pela ordem pedida.
  expect_equal(q$id, c("ind_env", "tbn", "sem_mdf", "baixo_peso"))
  expect_true(all(q$uls_n == 39))
  expect_true(all(q$uls_min <= q$uls_q1 & q$uls_q1 <= q$uls_med & q$uls_med <= q$uls_q3 & q$uls_q3 <= q$uls_max))
  # O local é uma ULS: está dentro da distribuição.
  expect_true(all(q$valor >= q$uls_min & q$valor <= q$uls_max))
  # Sem intervalo de confiança, não há comparação.
  expect_equal(q$estado[q$id == "ind_env"], "nao")
  x <- calcular("tbn", c("u13", "n2_24_11"), q$ano[q$id == "tbn"])
  expect_equal(q$valor[q$id == "tbn"], x$valor[1])
  expect_equal(q$ref[q$id == "tbn"], x$valor[2])
  i <- which(q$id == "tbn")
  expect_equal(unname(q$comp[[i]][["pt1"]]), calcular("tbn", "pt1", q$ano[i])$valor)
})

test_that("os destaques são só as diferenças significativas, das maiores para as menores", {
  q <- quadro_resumo(e_teste, c("tbn", "baixo_peso", "preterm", "nasc_35mais", "ind_env"))
  d <- destaques(q)
  expect_true(all(d$estado %in% c("melhor", "pior", "acima", "abaixo")))
  for (k in split(d, d$estado)) expect_equal(abs(k$dif), sort(abs(k$dif), decreasing = TRUE))
  expect_match(frase_destaque(d[1, ], "Norte"), "de Norte \\(")
})

test_that("um indicador sem dados fica de fora sem levar o quadro", {
  q <- suppressWarnings(quadro_resumo(e_teste, c("tbn", "indicador_que_nao_existe")))
  expect_equal(q$id, "tbn")
})

test_that("as peças do ecrã desenham-se", {
  q <- quadro_resumo(e_teste, c("tbn", "baixo_peso", "ind_env"))
  expect_match(spine_svg(q[2, ], "Norte"), "^<svg")
  expect_s3_class(tabela_resumo(q, e_teste), "shiny.tag.list")
  expect_s3_class(destaques_ui(q, e_teste), "shiny.tag.list")
  sem_ref <- e_teste; sem_ref$referencia <- NA_character_
  expect_s3_class(destaques_ui(q, sem_ref), "shiny.tag")
})

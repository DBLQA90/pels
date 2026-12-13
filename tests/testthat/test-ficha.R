# Fichas dos indicadores no modelo da DSIA.

test_that("cada indicador do catálogo tem ficha e a sua fonte existe", {
  f <- ficha_cat()
  expect_setequal(f$id, catalogo()$id)
  expect_true(all(f$grupo %in% fontes_cat()$grupo))
  expect_true(all(nzchar(f$nome_curto)))
  expect_true(all(is.na(f$tipo) | f$tipo %in% c("Recursos", "Processo", "Resultados", "Impacto")))
  cod <- unlist(strsplit(stats::na.omit(f$cod_ine), "; ", fixed = TRUE))
  expect_true(all(grepl("^\\d{7}$", cod)))
})

test_that("a ficha tem as 29 colunas do modelo da DSIA, pela ordem", {
  d <- ficha_dsia()
  expect_identical(names(d)[c(1, 3, 4, 5, 9, 11, 21, 28, 29)],
                   c("ID do indicador", "Indicador", "Nome curto", "Conceito / Definição", "Método de cálculo",
                     "Fonte / Sistema de Informação", "Código INE (se aplicável)", "Unidade de medida",
                     "url_bilhete_identidade SIARS (se aplicável)"))
  expect_equal(ncol(d), 29)
  expect_equal(nrow(d), nrow(catalogo()))
  tbn <- d[d$`ID do indicador` == "tbn", ]
  expect_match(tbn$`Método de cálculo`, "razão das somas")
  expect_match(tbn$`Período temporal disponível`, "^\\d{4} a \\d{4}$")
  mi <- d[d$`ID do indicador` == "mi", ]
  expect_match(mi$`Período temporal disponível`, "^\\d{4}-\\d{4} a \\d{4}-\\d{4}$")
  expect_identical(d$`Desagregação temporal`[d$`ID do indicador` == "mi"], "Triénios móveis (anual)")
  expect_match(d$`Desagregação geográfica`[d$`ID do indicador` == "sem_mdf"], "^ULS")
  # Campos que a revisão marcou "não" ficam em branco.
  expect_true(all(d$`Racional / Relevância` == ""))
})

test_that("as fichas escrevem-se em Excel", {
  f <- tempfile(fileext = ".xlsx")
  guardar_ficha_dsia(f)
  x <- openxlsx2::read_xlsx(f, "Perfis")
  expect_equal(dim(x), c(nrow(catalogo()), 29))
})

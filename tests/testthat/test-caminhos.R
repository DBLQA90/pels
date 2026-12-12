# O ZIP do GitHub tem de abrir no Windows (limite de 260 caracteres). Cada
# caminho, já dentro da pasta "pels-main/", fica abaixo de 100, e os nomes são
# ASCII sem espaços: nada de nomes de causas, indicadores ou unidades.

raiz <- normalizePath(test_path("..", ".."), mustWork = TRUE)

test_that("caminhos curtos e nomes ASCII", {
  skip_if_not(dir.exists(file.path(raiz, "R")), "fora da árvore de fontes")
  f <- list.files(raiz, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  f <- f[!grepl("^(\\.git|\\.Rproj\\.user|renv/library)/", f)]
  completo <- file.path("pels-main", f)
  longos <- completo[nchar(completo) > 100]
  expect_equal(longos, character(0))
  maus <- f[grepl("[^A-Za-z0-9._/-]", f)]
  expect_equal(maus, character(0))
})

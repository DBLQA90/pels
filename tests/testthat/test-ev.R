# Esperança de vida igual ao instantâneo ref/ev.csv (refeito com
# pipe/instantaneo.R): à nascença e aos 65, por sexo, nos dois modos de partilha
# e nas duas versões NUTS.

ref <- utils::read.csv(test_path("ref", "ev.csv"), encoding = "UTF-8", stringsAsFactors = FALSE)
ref$marca[is.na(ref$marca)] <- ""

id_de <- function(area, versao) {
  u <- geo_uni()
  ordem <- c("mun", "uls", "ulsp", "ulsg", paste0("n2_", versao), paste0("n3_", versao), "ars", "cont", "pais")
  vapply(area, function(a) {
    k <- u[u$nome == a & u$tipo %in% ordem, , drop = FALSE]
    k$id[order(match(k$tipo, ordem))][1]
  }, character(1))
}

for (caso in split(ref, list(ref$versao, ref$modo), drop = TRUE)) {
  versao <- substr(as.character(caso$versao[[1]]), 3, 4); modo <- caso$modo[[1]]
  test_that(paste("esperança de vida igual ao instantâneo:", versao, modo), {
    caso$uni <- id_de(caso$area, versao)
    expect_false(anyNA(caso$uni))
    for (g in split(caso, list(caso$id, caso$sexo), drop = TRUE)) {
      x <- calcular(g$id[[1]], unique(g$uni), sort(unique(g$ano)), modo = modo, sexo = g$sexo[[1]])
      m <- merge(g, x, by = c("uni", "ano"), suffixes = c(".ref", ""))
      rotulo <- paste(g$id[[1]], g$sexo[[1]])
      expect_equal(nrow(m), nrow(g), label = paste(rotulo, "linhas"))
      expect_equal(m$valor, m$valor.ref, tolerance = 1e-9, label = paste(rotulo, "valor"))
      expect_equal(m$li, m$li.ref, tolerance = 1e-9, label = paste(rotulo, "li"))
      expect_equal(m$marca, m$marca.ref, label = paste(rotulo, "marca"))
    }
  })
}

test_that("sem valores onde o instantâneo não tem", {
  x <- calcular("ev", c("u01", "pt"), 1993:2025)
  r <- ref[ref$area %in% c("Portugal") & ref$id == "ev" & ref$sexo == "HM" & ref$modo == "inteiro" & ref$versao == 2024, ]
  expect_setequal(x$ano[x$uni == "pt" & is.finite(x$valor)], r$ano)
})

# Os indicadores do capítulo "Quem somos?" não mudam sem se dar por isso: têm de
# coincidir com o instantâneo tests/testthat/ref/cap_a.csv, nos dois modos de
# partilha das ULS e nas duas versões NUTS. Depois de uma mudança deliberada nos
# dados ou no método, refaz-se com pipe/instantaneo.R e revê-se o diff.

ref <- utils::read.csv(test_path("ref", "cap_a.csv"), encoding = "UTF-8", stringsAsFactors = FALSE)

id_de <- function(area, versao) {
  u <- geo_uni()
  ordem <- c("mun", "uls", "ulsp", "ulsg", paste0("n2_", versao), paste0("n3_", versao), "ars", "cont", "pais")
  vapply(area, function(a) {
    c <- u[u$nome == a & u$tipo %in% ordem, , drop = FALSE]
    c$id[order(match(c$tipo, ordem))][1]
  }, character(1))
}

for (caso in split(ref, list(ref$versao, ref$modo), drop = TRUE)) {
  versao <- substr(as.character(caso$versao[[1]]), 3, 4); modo <- caso$modo[[1]]
  test_that(paste("capítulo A igual ao instantâneo:", versao, modo), {
    caso$uni <- id_de(caso$area, versao)
    expect_false(anyNA(caso$uni), label = paste("sem id:", paste(unique(caso$area[is.na(caso$uni)]), collapse = ", ")))
    for (id in unique(caso$id)) {
      r <- caso[caso$id == id, ]
      x <- calcular(id, unique(r$uni), sort(unique(r$ano)), modo = modo)
      m <- merge(r, x, by = c("uni", "ano"), suffixes = c(".ref", ""))
      expect_equal(nrow(m), nrow(r), label = paste(id, "linhas"))
      expect_equal(m$valor, m$valor.ref, tolerance = 1e-9, label = paste(id, "valor"))
      tem_ic <- is.finite(m$li.ref)
      if (any(tem_ic)) {
        expect_equal(m$li[tem_ic], m$li.ref[tem_ic], tolerance = 1e-9, label = paste(id, "li"))
        expect_equal(m$ls[tem_ic], m$ls.ref[tem_ic], tolerance = 1e-9, label = paste(id, "ls"))
      }
    }
  })
}

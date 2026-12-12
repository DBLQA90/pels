# Validação independente: os indicadores calculados pelo pels, município a
# município, contra os valores que o INE publica já calculados
# (tests/testthat/ref/ine.csv, de pipe/refs.R). O INE arredonda: a diferença
# admitida é meia unidade da última casa decimal que publica, mais uma folga
# mínima para a vírgula flutuante.

ref <- utils::read.csv(test_path("ref", "ine.csv"), encoding = "UTF-8", colClasses = c(dico = "character"))

casas <- function(x) {
  s <- format(x, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
  max(nchar(sub("^[^.]*\\.?", "", s)))
}

for (caso in split(ref, list(ref$id, ref$ano), drop = TRUE)) {
  id <- caso$id[[1]]; ano <- caso$ano[[1]]
  test_that(paste("igual ao INE:", id, ano), {
    # Na quebra de série das estimativas de população, o INE divide 2021 pela
    # média com o 31/12/2020 revisto (série 0012918, que só começa em 2021); o
    # pels usa o 31/12/2020 da série anterior (0008273). Diferenças de -2,5% a
    # +1%, decisão de método pendente (estimar o 2020 revisto a partir da
    # população média 0012915).
    if (id %in% c("tbn") && ano == 2021) skip("2021: população média na quebra de série 2020/2021 (decisão pendente)")
    caso$uni <- paste0("m", caso$dico)
    x <- calcular(id, caso$uni, ano)
    m <- merge(caso, x, by = c("uni", "ano"), suffixes = c(".ine", ""))
    expect_equal(nrow(m), nrow(caso))
    tol <- 0.5 * 10^-casas(caso$valor) + 1e-9
    fora <- m[!(abs(m$valor - m$valor.ine) <= tol), ]
    expect_true(nrow(fora) == 0, label = paste0(id, " ", ano, ": ", nrow(fora), " municípios fora (ex.: ",
                                                paste(utils::head(paste(fora$dico, round(fora$valor, 3), fora$valor.ine), 3),
                                                      collapse = "; "), ")"))
  })
}

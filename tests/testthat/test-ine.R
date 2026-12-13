# Validação independente: os indicadores calculados pelo pels, município a
# município, contra os valores que o INE publica já calculados
# (tests/testthat/ref/ine.csv, de pipe/refs.R). O INE arredonda: a diferença
# admitida é meia unidade da última casa decimal que publica, mais uma folga
# mínima para a vírgula flutuante. Com a base de 2021 por omissão (revista),
# a taxa bruta de natalidade de 2021 também coincide (ver test-base2020.R).

ref <- utils::read.csv(test_path("ref", "ine.csv"), encoding = "UTF-8", colClasses = c(dico = "character"))

# Exceções conhecidas: o INE publica os resíduos de Odivelas dentro dos de
# Loures, e a capitação de Loures é (Loures + Odivelas) / população dos dois.
# O pels não dá valor a Loures sozinho (ver completo_ctx em R/ctx.R).
EXCECOES <- data.frame(id = "residuos", dico = "1107")
excecao <- paste(ref$id, ref$dico) %in% paste(EXCECOES$id, EXCECOES$dico)
ref_exc <- ref[excecao, ]
ref <- ref[!excecao, ]

test_that("exceções: Loures sem valor de resíduos, com o motivo", {
  for (i in seq_len(nrow(ref_exc))) {
    x <- calcular(ref_exc$id[i], paste0("m", ref_exc$dico[i]), ref_exc$ano[i])
    expect_true(is.na(x$valor))
    expect_identical(x$razao, RAZAO_INCOMPLETO)
  }
})

casas <- function(x) {
  s <- format(x, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
  max(nchar(sub("^[^.]*\\.?", "", s)))
}

for (caso in split(ref, list(ref$id, ref$ano), drop = TRUE)) {
  id <- caso$id[[1]]; ano <- caso$ano[[1]]
  test_that(paste("igual ao INE:", id, ano), {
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

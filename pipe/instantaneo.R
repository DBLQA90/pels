# Instantâneos de regressão: tests/testthat/ref/cap_a.csv e ev.csv.
#
#   Rscript pipe/instantaneo.R
#
# Recalcula, com a própria pels e os dados em uso, os valores da mesma grelha de
# casos que já está nos ficheiros (área, versão NUTS, modo de partilha,
# indicador, sexo, ano) e reescreve-os. Corre-se só depois de uma mudança
# deliberada nos dados ou no método, e revê-se o diff antes de fazer commit:
# os testes de regressão existem para que nenhuma diferença passe sem ser vista.
#
# Os primeiros instantâneos (dezembro de 2026) vieram da aplicação de mortalidade;
# a pels não depende dela.

pkgload::load_all(".", quiet = TRUE)

id_de <- function(area, versao) {
  u <- geo_uni()
  ordem <- c("mun", "uls", "ulsp", "ulsg", paste0("n2_", versao), paste0("n3_", versao), "ars", "cont", "pais")
  vapply(area, function(a) {
    k <- u[u$nome == a & u$tipo %in% ordem, , drop = FALSE]
    k$id[order(match(k$tipo, ordem))][1]
  }, character(1))
}

refazer <- function(ficheiro, por_sexo) {
  ref <- utils::read.csv(ficheiro, encoding = "UTF-8", stringsAsFactors = FALSE, colClasses = c(versao = "character"))
  chaves <- c("area", "versao", "modo", "id", if (por_sexo) "sexo")
  grupos <- split(ref, ref[chaves], drop = TRUE)
  novo <- do.call(rbind, lapply(grupos, function(g) {
    versao <- substr(as.character(g$versao[[1]]), 3, 4)
    uni <- id_de(g$area[[1]], versao)
    if (is.na(uni)) stop("sem id: ", g$area[[1]], call. = FALSE)
    args <- list(g$id[[1]], uni, sort(unique(g$ano)), modo = g$modo[[1]])
    if (por_sexo) args$sexo <- g$sexo[[1]]
    x <- do.call(calcular, args)
    x <- x[is.finite(x$valor), ]
    out <- g[rep(1L, nrow(x)), chaves, drop = FALSE]
    out$ano <- x$ano; out$valor <- x$valor; out$li <- x$li %||% NA_real_; out$ls <- x$ls %||% NA_real_
    if ("marca" %in% names(ref)) { mk <- x$marca %||% rep("", nrow(x)); out$marca <- ifelse(is.na(mk), "", mk) }
    out
  }))
  # A ordem das linhas é a do ficheiro anterior, para o diff mostrar só valores.
  ref$.ordem <- seq_len(nrow(ref))
  novo <- merge(novo, ref[c(chaves, "ano", ".ordem")], by = c(chaves, "ano"), all.x = TRUE, sort = FALSE)
  novo <- novo[order(novo$.ordem, na.last = TRUE), names(ref)[names(ref) != ".ordem"]]
  ok <- merge(ref[c(chaves, "ano")], novo[c(chaves, "ano")])
  ref$.ordem <- NULL
  message(basename(ficheiro), ": ", nrow(ref), " linhas antes, ", nrow(novo), " agora, ", nrow(ok), " em comum")
  utils::write.csv(novo, ficheiro, row.names = FALSE, fileEncoding = "UTF-8", na = "NA")
}

refazer(file.path("tests", "testthat", "ref", "cap_a.csv"), por_sexo = FALSE)
refazer(file.path("tests", "testthat", "ref", "ev.csv"), por_sexo = TRUE)

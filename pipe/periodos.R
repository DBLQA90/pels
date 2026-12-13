# Período com valores de cada indicador (para a ficha técnica e as fichas no
# modelo da DSIA). Escreve inst/dados/periodos.parquet: id, inicio, fim.
# Corre no fim, com o armazém já construído: usa os cálculos do pacote.

construir_periodos <- function(raiz = ".") {
  Sys.setenv(PELS_DADOS = file.path(raiz, "inst", "dados"))
  pkgload::load_all(raiz, quiet = TRUE, export_all = TRUE)
  p <- calcular_periodos()
  nanoparquet::write_parquet(p, file.path(raiz, "inst", "dados", "periodos.parquet"))
  message("   ", sum(!is.na(p$inicio)), " de ", nrow(p), " indicadores com valores")
  invisible(p)
}

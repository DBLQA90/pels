# Compara o armazém atual com outro (de uma versão anterior), tabela a tabela.
#
#   Rscript pipe/comparar.R <pasta de outro armazém> [pasta deste = inst/dados]
#
# Para cada tabela: linhas só num dos lados e, nas comuns, a maior diferença
# absoluta e relativa do valor, com os casos maiores. Serve para ver o que uma
# atualização mudou antes de a publicar.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop("Uso: Rscript pipe/comparar.R <outro armazém> [este]", call. = FALSE)
outro <- args[[1]]
este <- if (length(args) > 1) args[[2]] else file.path("inst", "dados")
CHAVES <- list(pop = c("ano", "geo", "sexo", "idade"), nasc = c("ano", "geo", "idade", "idade_sup"),
               censo = c("ano", "geo", "idade"), pesos = c("uni", "dico", "base", "ano"),
               obit = c("ano", "geo", "sexo", "idade"), obit_esp = c("ano", "geo", "sexo"),
               obit_inf = c("ano", "geo", "sexo"))
for (n in names(CHAVES)) {
  fa <- file.path(outro, paste0(n, ".parquet")); fb <- file.path(este, paste0(n, ".parquet"))
  if (!file.exists(fa) || !file.exists(fb)) { message(n, ": falta num dos lados"); next }
  a <- as.data.frame(nanoparquet::read_parquet(fa)); b <- as.data.frame(nanoparquet::read_parquet(fb))
  k <- CHAVES[[n]]; v <- setdiff(names(a), k)[1]
  ka <- do.call(paste, c(a[k], sep = "|")); kb <- do.call(paste, c(b[k], sep = "|"))
  m <- merge(a, b, by = k, suffixes = c(".antes", ".agora"))
  d <- m[[paste0(v, ".agora")]] - m[[paste0(v, ".antes")]]
  rel <- abs(d) / pmax(abs(m[[paste0(v, ".antes")]]), 1)
  cat(sprintf("\n%-9s antes %d, agora %d linhas; só antes %d, só agora %d; comuns %d, diferentes %d; máx. |dif| %.4g, máx. rel. %.3g\n",
              n, nrow(a), nrow(b), sum(!ka %in% kb), sum(!kb %in% ka), nrow(m), sum(abs(d) > 1e-6, na.rm = TRUE),
              max(abs(d), 0, na.rm = TRUE), max(rel, 0, na.rm = TRUE)))
  if (any(!ka %in% kb)) cat("  só antes, ex.:", head(ka[!ka %in% kb], 5), "\n")
  if (any(!kb %in% ka)) cat("  só agora, ex.:", head(kb[!kb %in% ka], 5), "\n")
  if (any(abs(d) > 1e-6, na.rm = TRUE)) {
    o <- order(-rel)[1:min(5, sum(abs(d) > 1e-6, na.rm = TRUE))]
    print(cbind(m[o, k, drop = FALSE], antes = m[[paste0(v, ".antes")]][o], agora = m[[paste0(v, ".agora")]][o]), row.names = FALSE)
  }
}

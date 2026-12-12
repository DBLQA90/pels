# Ponte, parte 3: fronteiras para os mapas, a partir das da app actual (CAOP via
# geopt, simplificadas, com as ilhas reposicionadas em caixas).
#
#   Rscript pipe/ponte_mapas.R [pasta-da-app-actual]
#
# Escreve inst/geo/mapa_<nivel>.parquet (id, parte, anel, x, y) com os ids do
# pels, e inst/geo/mapa_caixas.parquet (as caixas das ilhas).

args <- commandArgs(trailingOnly = TRUE)
antiga <- normalizePath(if (length(args) > 0) args[[1]] else "../scripts/mortality-app-smr", mustWork = TRUE)
raiz <- normalizePath(".", mustWork = TRUE)
uni <- utils::read.csv(file.path(raiz, "inst", "geo", "uni.csv"), encoding = "UTF-8", colClasses = "character")

niveis <- list(mun = c("municipio", "mun"), uls = c("uls", "uls|ulsp"), n3_24 = c("nuts3_2024", "n3_24"),
               n2_24 = c("nuts2_2024", "n2_24"), n3_13 = c("nuts3_2013", "n3_13"), n2_13 = c("nuts2_2013", "n2_13"))
for (n in names(niveis)) {
  b <- readRDS(file.path(antiga, "data", "boundaries", paste0(niveis[[n]][1], ".rds")))
  p <- b$polygons
  p <- p[!is.na(p$id), , drop = FALSE]
  u <- uni[grepl(paste0("^(", niveis[[n]][2], ")$"), uni$tipo), ]
  id <- u$id[match(p$id, u$nome)]
  if (anyNA(id)) stop(n, ": sem id para ", paste(unique(p$id[is.na(id)]), collapse = ", "))
  out <- data.frame(id = id, parte = as.character(p$piece), anel = as.character(p$hole), x = p$x, y = p$y)
  nanoparquet::write_parquet(out, file.path(raiz, "inst", "geo", paste0("mapa_", n, ".parquet")))
  message(n, ": ", length(unique(out$id)), " unidades, ", nrow(out), " pontos")
}
f <- readRDS(file.path(antiga, "data", "boundaries", "municipio.rds"))$frames
nanoparquet::write_parquet(data.frame(caixa = as.character(f$group), x = f$x, y = f$y), file.path(raiz, "inst", "geo", "mapa_caixas.parquet"))

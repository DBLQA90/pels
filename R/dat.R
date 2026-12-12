# Leitura do armazém e dos ficheiros de referência.
#
# O armazém (inst/dados/*.parquet) e a geografia (inst/geo/*.csv) vêm com o
# pacote. PELS_DADOS aponta para outra pasta de dados, p. ex. num servidor que
# os actualiza sem reinstalar a app. Cada ficheiro é lido uma vez por sessão.

.cache <- new.env(parent = emptyenv())

pasta_inst <- function(...) {
  p <- system.file(..., package = "pels")
  if (!nzchar(p)) stop("Ficheiro em falta no pacote: ", file.path(...), call. = FALSE)
  p
}

pasta_dados <- function() {
  p <- Sys.getenv("PELS_DADOS")
  if (nzchar(p)) normalizePath(p, mustWork = TRUE) else pasta_inst("dados")
}

em_cache <- function(chave, f) {
  if (!exists(chave, envir = .cache, inherits = FALSE)) assign(chave, f(), envir = .cache)
  get(chave, envir = .cache, inherits = FALSE)
}

limpar_cache <- function() rm(list = ls(.cache, all.names = TRUE), envir = .cache)

# Uma tabela do armazém: pop, nasc, censo, pesos...
dados <- function(nome) {
  em_cache(paste0("pq:", nome), function() {
    as.data.frame(nanoparquet::read_parquet(file.path(pasta_dados(), paste0(nome, ".parquet"))))
  })
}

ler_csv_inst <- function(...) {
  utils::read.csv(pasta_inst(...), encoding = "UTF-8", stringsAsFactors = FALSE,
                  colClasses = "character", na.strings = "")
}

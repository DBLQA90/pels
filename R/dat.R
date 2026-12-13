# Leitura do armazém e dos ficheiros de referência.
#
# O armazém (as tabelas parquet de inst/dados) não está no git: constrói-se com
# o pipeline (pipe/tudo.R) e publica-se como anexo de uma versão (release) do
# GitHub (pipe/publicar.R), que inst/dados.dcf identifica. A pasta usada é, por
# esta ordem:
#   1. PELS_DADOS, se estiver definida (p. ex. num servidor que atualiza os dados
#      sem reinstalar a app);
#   2. inst/dados, se tiver o armazém (quem correu o pipeline);
#   3. a cache do utilizador, onde a versão indicada em inst/dados.dcf é
#      descarregada na primeira utilização.
# A geografia (inst/geo) vem com o pacote. Cada ficheiro é lido uma vez por
# sessão.

.cache <- new.env(parent = emptyenv())

pasta_inst <- function(...) {
  p <- system.file(..., package = "pels")
  if (!nzchar(p)) stop("Ficheiro em falta no pacote: ", file.path(...), call. = FALSE)
  p
}

tem_armazem <- function(p) nzchar(p) && file.exists(file.path(p, "pop.parquet"))

# A base revista de 2021 precisa de pop_r2020 (armazéns de 12/12/2026 em diante).
exigir_pop_r2020 <- function() {
  if (!file.exists(file.path(pasta_dados(), "pop_r2020.parquet"))) {
    stop("O armazém de dados não tem a população de 2020 revista (pop_r2020): atualize os dados ou escolha ",
         "outra base para 2021 em Definições.", call. = FALSE)
  }
  invisible(TRUE)
}

pasta_dados <- function() {
  em_cache("pasta_dados", function() {
    p <- Sys.getenv("PELS_DADOS")
    if (nzchar(p)) return(normalizePath(p, mustWork = TRUE))
    p <- system.file("dados", package = "pels")
    if (tem_armazem(p)) return(p)
    v <- versao_dados()
    p <- file.path(tools::R_user_dir("pels", "data"), v$tag)
    if (!tem_armazem(p)) obter_dados(v, p)
    p
  })
}

versao_dados <- function() {
  f <- system.file("dados.dcf", package = "pels")
  if (!nzchar(f)) stop("Sem armazém de dados: corra o pipeline (pipe/tudo.R) ou indique PELS_DADOS.", call. = FALSE)
  as.list(read.dcf(f)[1, ])
}

# Descarrega o armazém da versão `v` (tag, repo, id do anexo, md5) para `pasta`.
# Com GITHUB_PAT ou GITHUB_TOKEN usa a API, que serve também o repositório
# privado; sem token, o endereço público do anexo.
obter_dados <- function(v, pasta) {
  zip <- tempfile(fileext = ".zip")
  on.exit(unlink(zip), add = TRUE)
  token <- Sys.getenv("GITHUB_PAT", Sys.getenv("GITHUB_TOKEN"))
  message("A descarregar os dados (", v$tag, ")...")
  ok <- tryCatch({
    if (nzchar(token)) {
      utils::download.file(sprintf("https://api.github.com/repos/%s/releases/assets/%s", v$repo, v$id), zip,
                           mode = "wb", quiet = TRUE,
                           headers = c(Authorization = paste("Bearer", token), Accept = "application/octet-stream"))
    } else {
      utils::download.file(sprintf("https://github.com/%s/releases/download/%s/dados.zip", v$repo, v$tag), zip,
                           mode = "wb", quiet = TRUE)
    }
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok || !file.exists(zip)) {
    stop("Não consegui descarregar os dados (", v$tag, "). Com o repositório privado é preciso um token do GitHub ",
         "em GITHUB_PAT; em alternativa, indique uma pasta com o armazém em PELS_DADOS.", call. = FALSE)
  }
  if (!identical(unname(tools::md5sum(zip)), v$md5)) stop("Os dados descarregados não conferem (md5).", call. = FALSE)
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  utils::unzip(zip, exdir = pasta, junkpaths = TRUE)
  if (!tem_armazem(pasta)) stop("O anexo ", v$tag, " não tem o armazém.", call. = FALSE)
  invisible(pasta)
}

em_cache <- function(chave, f) {
  if (!exists(chave, envir = .cache, inherits = FALSE)) assign(chave, f(), envir = .cache)
  get(chave, envir = .cache, inherits = FALSE)
}

limpar_cache <- function() rm(list = ls(.cache, all.names = TRUE), envir = .cache)

# As linhas de uma tabela em certos anos, sem percorrer a tabela inteira (um
# índice das linhas de cada ano, guardado) nem o custo de `[.data.frame`.
linhas_anos <- function(d, anos, chave) {
  idx <- em_cache(paste0("anos:", chave), function() split(seq_len(nrow(d)), d$ano))
  i <- unlist(idx[intersect(as.character(anos), names(idx))], use.names = FALSE)
  linhas_df(d, if (is.null(i)) integer(0) else sort(i))
}

linhas_df <- function(d, i) {
  x <- lapply(d, `[`, i)
  attr(x, "row.names") <- .set_row_names(length(i))
  class(x) <- "data.frame"
  x
}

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

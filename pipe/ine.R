# Cliente do INE para o pipeline: pedidos à API JSON com cache local e repetição.
#
# Cada pedido (indicador + dimensões fixadas) fica guardado em PELS_BRUTOS (por
# omissão a pasta de cache do utilizador, fora do repositório) e não volta a ser
# pedido, salvo com renovar = TRUE. O INE responde a rajadas com "429 Too Many
# Requests": entre pedidos há uma pausa, e um pedido falhado espera cada vez mais
# antes de repetir.
#
# Fala diretamente com a API (pindica.jsp e pindicaMeta.jsp) com o curl e o
# jsonlite: o pacote ineptr2 levava 40 s por pedido e esbarrava nos limites do
# INE, quando o mesmo pedido direto responde em meio segundo.

API_INE <- "https://www.ine.pt/ine/json_indicador/"

pasta_brutos <- function(...) {
  p <- Sys.getenv("PELS_BRUTOS", file.path(tools::R_user_dir("pels", "cache"), "ine"))
  p <- file.path(p, ...)
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
  p
}

# Um pedido à API, com repetição e esperas crescentes; devolve o JSON lido.
pedir_ine <- function(url, etiqueta, tentativas = 6, espera = 20) {
  for (i in seq_len(tentativas)) {
    r <- tryCatch({
      h <- curl::new_handle(timeout = 900, connecttimeout = 60)
      x <- curl::curl_fetch_memory(url, handle = h)
      if (x$status_code != 200) stop("HTTP ", x$status_code)
      j <- jsonlite::fromJSON(rawToChar(x$content), simplifyVector = FALSE)
      ok <- j[[1]]$Sucesso
      # Um pedido inválido não melhora com a repetição.
      if (!is.null(ok) && is.null(ok$Verdadeiro)) list(recusa = jsonlite::toJSON(ok, auto_unbox = TRUE)) else j[[1]]
    }, error = function(e) {
      message("  ", etiqueta, ": ", conditionMessage(e))
      NULL
    })
    if (!is.null(r$recusa)) stop("O INE recusou o pedido ", etiqueta, ": ", r$recusa, call. = FALSE)
    if (!is.null(r)) {
      Sys.sleep(as.numeric(Sys.getenv("PELS_PAUSA", "0.5")))
      return(r)
    }
    if (i < tentativas) Sys.sleep(espera * 2^(i - 1))
  }
  stop("O INE não respondeu: ", etiqueta, call. = FALSE)
}

ficheiro_cache <- function(tipo, indicador, dims = list()) {
  chave <- if (length(dims)) paste(names(dims), unlist(dims), sep = "=", collapse = "&") else "tudo"
  chave <- gsub("[^A-Za-z0-9=&_-]", "_", chave)
  if (nchar(chave) > 60) {
    f <- tempfile(); writeLines(chave, f); chave <- substr(unname(tools::md5sum(f)), 1, 16); unlink(f)
  }
  file.path(pasta_brutos(indicador), paste0(tipo, "_", chave, ".rds"))
}

# Metadados (categorias de cada dimensão) de um indicador: dim_num, categ_cod,
# categ_dsg, categ_nivel.
ine_meta <- function(indicador, renovar = FALSE) {
  f <- ficheiro_cache("meta", indicador)
  if (file.exists(f) && !renovar) return(readRDS(f))
  j <- pedir_ine(paste0(API_INE, "pindicaMeta.jsp?varcd=", indicador, "&lang=PT"), paste("meta", indicador))
  cats <- unlist(j$Dimensoes$Categoria_Dim, recursive = FALSE)
  cats <- unlist(cats, recursive = FALSE)
  m <- do.call(rbind, lapply(cats, function(k) {
    # cat_id é o código que a API aceita nos pedidos; categ_cod é por vezes
    # outro ("T-LES" para o cat_id "TLES").
    data.frame(dim_num = as.integer(k$dim_num), categ_cod = as.character(k$cat_id %||% k$categ_cod),
               categ_dsg = limpar(k$categ_dsg), categ_nivel = as.character(k$categ_nivel %||% NA))
  }))
  saveRDS(m, f)
  m
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Anos (ou períodos) publicados por um indicador.
ine_anos <- function(indicador, renovar = FALSE) {
  m <- ine_meta(indicador, renovar)
  a <- suppressWarnings(as.integer(m$categ_dsg[m$dim_num == 1]))
  sort(unique(a[!is.na(a)]))
}

# Código do período de um ano: "S7A2021" nos indicadores anuais.
codigo_ano <- function(indicador, ano) {
  m <- ine_meta(indicador)
  m <- m[m$dim_num == 1, ]
  cod <- m$categ_cod[m$categ_dsg == as.character(ano)]
  if (length(cod) != 1) stop(indicador, ": ano ", ano, " não publicado", call. = FALSE)
  cod
}

# Dados de um indicador com as dimensões dadas fixadas (dim1 = "S7A2021", dim3 =
# "T", ...). Devolve geocod, geodsg, dim_1 (o rótulo do período), dim_N e
# dim_N_t das outras dimensões, e valor (NA onde o INE não publica).
ine_dados <- function(indicador, ..., renovar = FALSE) {
  dims <- list(...)
  f <- ficheiro_cache("dados", indicador, dims)
  if (file.exists(f) && !renovar) return(readRDS(f))
  q <- if (length(dims)) paste0("&", paste0("D", substring(names(dims), 2), "=", unlist(dims), collapse = "&")) else ""
  etiqueta <- paste(indicador, paste(unlist(dims), collapse = " "))
  j <- pedir_ine(paste0(API_INE, "pindica.jsp?op=2&varcd=", indicador, q, "&lang=PT"), etiqueta)
  partes <- lapply(names(j$Dados), function(per) {
    linhas <- j$Dados[[per]]
    campos <- unique(unlist(lapply(linhas, names)))
    campos <- setdiff(campos, c("ind_string", "sinal_conv", "sinal_conv_desc"))
    x <- as.data.frame(lapply(stats::setNames(campos, campos), function(k) {
      vapply(linhas, function(l) if (is.null(l[[k]])) NA_character_ else as.character(l[[k]]), "")
    }), stringsAsFactors = FALSE)
    x$dim_1 <- per
    x
  })
  r <- do.call(rbind, partes)
  if (is.null(r) || nrow(r) == 0) stop("O INE não devolveu dados: ", etiqueta, call. = FALSE)
  if (!"valor" %in% names(r)) r$valor <- NA_character_
  for (n in grep("_t$|^geodsg$", names(r), value = TRUE)) r[[n]] <- limpar(r[[n]])
  r$geocod <- as.character(r$geocod)
  r$valor <- suppressWarnings(as.numeric(r$valor))
  saveRDS(r, f)
  r
}

# Os rótulos do INE vêm por vezes com espaços (incluindo não ASCII) a mais.
limpar <- function(x) gsub("^[\\s\\p{Z}]+|[\\s\\p{Z}]+$", "", as.character(x), perl = TRUE)

ROTULOS_TOTAL <- c("Total", "HM", "MF")

# Código da categoria "total" de uma dimensão, para a fixar.
codigo_total <- function(indicador, dim) {
  m <- ine_meta(indicador)
  m <- m[m$dim_num == dim, ]
  cod <- m$categ_cod[m$categ_dsg %in% ROTULOS_TOTAL]
  if (length(cod) < 1) stop(indicador, ": a dimensão ", dim, " não tem total", call. = FALSE)
  cod[[1]]
}

# Qual o indicador que serve cada ano, quando há várias edições de uma série: a
# mais recente que publica o ano (as edições vêm da mais antiga para a mais nova).
plano_edicoes <- function(edicoes, anos = NULL) {
  plano <- list()
  for (ind in edicoes) for (a in ine_anos(ind)) plano[[as.character(a)]] <- ind
  out <- data.frame(ano = as.integer(names(plano)), ind = unlist(plano, use.names = FALSE))
  if (!is.null(anos)) out <- out[out$ano %in% anos, ]
  out[order(out$ano), ]
}

# Geografia: o DICO são os últimos quatro caracteres de um código municipal do
# INE (sete caracteres), igual em todas as versões NUTS; nos Censos o código tem
# cinco (NUTS I + DICO). Portugal é "PT" e o
# Continente "1". Devolve o geo do armazém ou NA para o resto (regiões, "Ignorado").
geo_ine <- function(geocod, dicos) {
  out <- rep(NA_character_, length(geocod))
  mun <- nchar(geocod) == 7 & substr(geocod, 4, 7) %in% dicos
  out[mun] <- substr(geocod[mun], 4, 7)
  # Os Censos escrevem o município como NUTS I + DICO ("10901").
  cen <- nchar(geocod) == 5 & substr(geocod, 2, 5) %in% dicos
  out[cen] <- substr(geocod[cen], 2, 5)
  out[geocod == "PT"] <- "pt"
  out[geocod == "1"] <- "pt1"
  out
}

# Limite inferior de um grupo etário do INE ("0 - 4 anos", "85 e mais anos",
# "Menos de 1 ano" = 0).
idade_inf <- function(x) {
  x <- limpar(x)
  out <- suppressWarnings(as.integer(sub("^([0-9]+).*$", "\\1", x)))
  out[grepl("^Menos de", x)] <- 0L
  out
}

escrever_pq <- function(x, nome, raiz = ".") {
  x <- as.data.frame(x)
  rownames(x) <- NULL
  nanoparquet::write_parquet(x, file.path(raiz, "inst", "dados", paste0(nome, ".parquet")))
  message("escrito ", nome, ".parquet: ", nrow(x), " linhas")
}

escrever_csv <- function(x, ..., raiz = ".") {
  utils::write.csv(x, file.path(raiz, ...), row.names = FALSE, fileEncoding = "UTF-8", na = "")
}

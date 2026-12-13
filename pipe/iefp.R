# Desemprego registado no IEFP, por município do Continente. Escreve
# inst/dados/iefp.parquet:
#   ano, geo, sexo, desemp, meses
# desemp é a média anual dos desempregados inscritos no fim de cada mês (H e M;
# a soma dá ambos os sexos), meses o número de meses publicados nesse ano. geo é
# o DICO ou "pt1" (a linha Continente do IEFP). Os Açores e a Madeira não estão:
# o IEFP só cobre o Continente.
#
# A fonte são as folhas mensais "Desemprego registado por concelhos" (ODS),
# todas ligadas na página de estatísticas do IEFP, desde janeiro de 2013. Cada
# ficheiro guarda-se na cache (PELS_BRUTOS/iefp) e não se volta a pedir, salvo os
# meses de renovar_desde em diante.

IEFP_PAGINA <- "https://www.iefp.pt/estatisticas"
IEFP_MESES <- c(janeiro = 1, fevereiro = 2, "março" = 3, abril = 4, maio = 5, junho = 6, julho = 7, agosto = 8,
                setembro = 9, outubro = 10, novembro = 11, dezembro = 12)
IEFP_MESES_MIN <- 11L # um ano entra com 11 ou 12 meses publicados

iefp_ligacoes <- function() {
  h <- curl::curl_fetch_memory(IEFP_PAGINA, handle = curl::new_handle(timeout = 120, useragent = "pels"))
  if (h$status_code != 200) stop("O IEFP respondeu ", h$status_code, call. = FALSE)
  html <- rawToChar(h$content)
  Encoding(html) <- "UTF-8"
  url <- unique(regmatches(html, gregexpr("documents/10181/[0-9]+/SIE\\+-\\+Desemprego\\+registado\\+por\\+concelhos\\+[^/\"?]+\\.ods/[^\"?]+", html))[[1]])
  nome <- utils::URLdecode(sub(".*concelhos\\+([^/]+)\\.ods/.*", "\\1", url))
  partes <- strsplit(tolower(nome), "+", fixed = TRUE)
  data.frame(url = paste0("https://www.iefp.pt/", url),
             mes = unname(IEFP_MESES[vapply(partes, `[`, "", 1)]),
             ano = as.integer(vapply(partes, `[`, "", 2)), stringsAsFactors = FALSE)
}

# Nome em maiúsculas, sem acentos nem pontuação, para casar os concelhos do IEFP
# com os municípios.
chave_nome <- function(x) {
  x <- toupper(iconv(x, "UTF-8", "ASCII//TRANSLIT"))
  # O IEFP abrevia alguns nomes ("Freixo Espada à Cinta"): sem as partículas.
  x <- gsub("\\b(DE|DA|DO|DAS|DOS)\\b", " ", x)
  gsub("[^A-Z]", "", x)
}

iefp_mes <- function(ficheiro, mun) {
  # Alguns meses (fevereiro de 2017) são xlsx com extensão .ods.
  zip <- utils::unzip(ficheiro, list = TRUE)$Name
  x <- if ("content.xml" %in% zip) {
    suppressMessages(readODS::read_ods(ficheiro, sheet = "Quadro_I", col_names = FALSE))
  } else {
    wb <- openxlsx2::wb_load(ficheiro)
    folha <- intersect(c("Quadro_I", "Quadro I"), openxlsx2::wb_get_sheet_names(wb))[1]
    openxlsx2::read_xlsx(ficheiro, sheet = if (is.na(folha)) 1 else folha, col_names = FALSE,
                         skip_empty_rows = FALSE, skip_empty_cols = FALSE)
  }
  x <- as.data.frame(x)
  x[] <- lapply(x, as.character)
  # A posição das colunas muda de mês para mês e os cabeçalhos são células
  # fundidas: lê-se a coluna dos concelhos pelo cabeçalho e, em cada linha, os
  # números pela ordem (homens, mulheres, tempo de inscrição, situação, total).
  cab <- which(apply(x, 1, function(r) any(r %in% "Concelho")))[1]
  col_conc <- which(x[cab, ] %in% "Concelho")[1]
  numeros <- function(r) {
    v <- suppressWarnings(as.numeric(unlist(r)))
    v[!is.na(v)]
  }
  d <- x[(cab + 1):nrow(x), , drop = FALSE]
  conc <- d[[col_conc]]
  antes <- d[[col_conc - 1]]
  cont <- which(apply(d, 1, function(r) any(r %in% "Continente")))[1]
  # Sem as linhas de totais e os cabeçalhos repetidos em cada página.
  e_conc <- !is.na(conc) & !conc %in% c("Concelho", "Género") & !(antes %in% "Total")
  i <- c(which(e_conc), cont)
  v <- lapply(i, function(k) numeros(d[k, (col_conc + 1):ncol(d)]))
  geo <- c(mun$dico[match(chave_nome(conc[which(e_conc)]), mun$chave)], "pt1")
  if (anyNA(geo)) stop("Concelhos do IEFP sem município: ", paste(conc[which(e_conc)][is.na(geo)], collapse = ", "), call. = FALSE)
  ok <- vapply(v, function(z) length(z) >= 3 && abs(z[1] + z[2] - z[length(z)]) < 0.5, logical(1))
  if (!all(ok)) stop("Linhas sem homens + mulheres = total em ", basename(ficheiro), ": ",
                     paste(c(conc[which(e_conc)], "Continente")[!ok], collapse = ", "), call. = FALSE)
  out <- data.frame(geo = geo, H = vapply(v, `[`, 0, 1), M = vapply(v, `[`, 0, 2), stringsAsFactors = FALSE)
  # Conferir: os municípios somam o Continente (homens e mulheres).
  n <- nrow(out)
  if (abs(sum(out$H[-n]) - out$H[n]) > 0.5 || abs(sum(out$M[-n]) - out$M[n]) > 0.5) {
    stop("Os concelhos não somam o Continente em ", basename(ficheiro), call. = FALSE)
  }
  # Um município pode vir em duas linhas (Sertã, de julho de 2024 a março de
  # 2025, com uma segunda linha em Lisboa e Vale do Tejo): somam-se.
  stats::aggregate(cbind(H, M) ~ geo, out, sum)
}

# Até 4 tentativas (o servidor corta ligações às vezes); grava por um ficheiro
# temporário para não deixar um ficheiro partido na cache.
iefp_descarregar <- function(url, f, tentativas = 4) {
  tmp <- paste0(f, ".parte")
  for (k in seq_len(tentativas)) {
    ok <- tryCatch({ curl::curl_download(url, tmp, handle = curl::new_handle(timeout = 120, useragent = "pels")); TRUE },
                   error = function(e) FALSE)
    if (ok) return(invisible(file.rename(tmp, f)))
    Sys.sleep(5 * 2^(k - 1))
  }
  unlink(tmp)
  stop("O IEFP não respondeu: ", basename(f), call. = FALSE)
}

construir_iefp <- function(raiz = ".", renovar_desde = Inf) {
  mun <- utils::read.csv(file.path(raiz, "inst", "geo", "mun.csv"), encoding = "UTF-8", colClasses = "character")
  mun <- mun[substr(mun$dico, 1, 2) <= "18", , drop = FALSE] # Continente: distritos 01-18
  mun$chave <- chave_nome(mun$nome)
  stopifnot(!anyDuplicated(mun$chave))
  lig <- iefp_ligacoes()
  message("   ", nrow(lig), " meses na página do IEFP (", min(lig$ano), "-", max(lig$ano), ")")
  pasta <- pasta_brutos("iefp")
  meses <- lapply(seq_len(nrow(lig)), function(i) {
    f <- file.path(pasta, sprintf("%d-%02d.ods", lig$ano[i], lig$mes[i]))
    if (!file.exists(f) || lig$ano[i] >= renovar_desde) {
      iefp_descarregar(lig$url[i], f)
      Sys.sleep(1)
    }
    m <- iefp_mes(f, mun)
    m$ano <- lig$ano[i]; m$mes <- lig$mes[i]
    m
  })
  x <- do.call(rbind, meses)
  longo <- rbind(data.frame(x[c("ano", "mes", "geo")], sexo = "H", v = x$H),
                 data.frame(x[c("ano", "mes", "geo")], sexo = "M", v = x$M))
  a <- stats::aggregate(v ~ ano + geo + sexo, longo, mean)
  n <- stats::aggregate(mes ~ ano, unique(x[c("ano", "mes")]), length)
  a$meses <- n$mes[match(a$ano, n$ano)]
  a <- a[a$meses >= IEFP_MESES_MIN, , drop = FALSE]
  out <- data.frame(ano = as.integer(a$ano), geo = a$geo, sexo = a$sexo, desemp = a$v, meses = as.integer(a$meses))
  out <- out[order(out$ano, out$geo, out$sexo), ]
  nanoparquet::write_parquet(out, file.path(raiz, "inst", "dados", "iefp.parquet"))
  message("   anos ", paste(range(out$ano), collapse = "-"), "; incompletos: ",
          paste(n$ano[n$mes < 12], "(", n$mes[n$mes < 12], " meses)", collapse = ", "))
  invisible(out)
}

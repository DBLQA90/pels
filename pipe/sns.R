# Cuidados de saúde primários, do Portal da Transparência do SNS
# (transparencia.sns.gov.pt, API Opendatasoft, pública). Escreve
# inst/dados/csp.parquet: ano, mes, uni (id da ULS), medida, valor
#   inscritos      utentes inscritos
#   sem_mdf        utentes sem médico de família atribuído
#   consultados    utentes com consulta médica no último ano (taxa x inscritos)
#   mama_n, mama_d mulheres de 50-69 anos com mamografia nos últimos 2 anos, e
#                  as elegíveis (contagem / proporção)
#   colo_n, colo_d mulheres de 25-59 anos com colpocitologia atualizada
#   ccr_n, ccr_d   utentes de 50-74 anos com rastreio do cancro do cólon e reto
# Por ULS, desde janeiro de 2024 (antes os dados são por ACES, sem
# correspondência com as ULS). Mensal; os rastreios acumulam ao longo do ano
# civil, por isso só dezembro dá o valor do ano.

API_SNS <- "https://transparencia.sns.gov.pt/api/explore/v2.1/catalog/datasets/"
SNS_UTENTES <- "utentes-inscritos-em-cuidados-de-saude-primarios"
SNS_RASTREIOS <- "rastreios-oncologicos"
# Nomes do portal que diferem dos da geografia (inst/geo/uni.csv).
SNS_NOMES <- c("ULS Gaia/Espinho" = "ULS Vila Nova de Gaia/Espinho",
               "ULS Póvoa Varzim/Vila Conde" = "ULS Póvoa de Varzim/Vila do Conde",
               "ULS Póvoa Varzim/Vila do Conde" = "ULS Póvoa de Varzim/Vila do Conde",
               "ULS Trás-os-Montes Alto Douro" = "ULS Trás-os-Montes e Alto Douro")

sns_dataset <- function(id) {
  x <- curl::curl_fetch_memory(paste0(API_SNS, id, "/exports/json"),
                               handle = curl::new_handle(timeout = 300, connecttimeout = 60))
  if (x$status_code != 200) stop("SNS: HTTP ", x$status_code, " em ", id, call. = FALSE)
  jsonlite::fromJSON(rawToChar(x$content))
}

construir_csp <- function(raiz = ".") {
  uni <- utils::read.csv(file.path(raiz, "inst", "geo", "uni.csv"), encoding = "UTF-8", colClasses = "character")
  uls <- uni[uni$tipo %in% c("uls", "ulsp"), ]
  id_uls <- function(area) {
    n <- sub("^(Área dos )?CSP da ", "", area)
    n <- gsub(" */ *", "/", n)
    n <- ifelse(n %in% names(SNS_NOMES), SNS_NOMES[n], n)
    id <- uls$id[match(n, uls$nome)]
    if (anyNA(id)) stop("ULS sem correspondência: ", paste(unique(area[is.na(id)]), collapse = "; "), call. = FALSE)
    id
  }
  longo <- function(d, periodo, area, medidas) {
    d <- d[d[[periodo]] >= "2024-01", ]
    ids <- id_uls(d[[area]])
    do.call(rbind, lapply(names(medidas), function(m) {
      data.frame(ano = as.integer(substr(d[[periodo]], 1, 4)), mes = as.integer(substr(d[[periodo]], 6, 7)),
                 uni = ids, medida = m, valor = as.numeric(medidas[[m]](d)))
    }))
  }
  u <- sns_dataset(SNS_UTENTES)
  a <- longo(u, "periodo", "aces", list(
    inscritos = function(d) d$utentes_inscritos_csp,
    sem_mdf = function(d) d$total_utentes_sem_mdf_atribuido,
    consultados = function(d) d$taxa_de_utilizacao_consultas_medicas_1_ano_todos_os_utentes / 100 * d$utentes_inscritos_csp
  ))
  r <- sns_dataset(SNS_RASTREIOS)
  eleg <- function(n, p) ifelse(is.finite(p) & p > 0, n / p * 100, NA_real_)
  b <- longo(r, "tempo", "area_csp", list(
    mama_n = function(d) d$contagem_de_mulheres_com_registo_de_mamografia_nos_ultimos_dois_anos,
    mama_d = function(d) eleg(d$contagem_de_mulheres_com_registo_de_mamografia_nos_ultimos_dois_anos, d$proporcao_mulheres_50_70_a_c_mamogr_2_anos),
    colo_n = function(d) d$contagem_de_mulheres_com_colpocitologia_atualizada,
    colo_d = function(d) eleg(d$contagem_de_mulheres_com_colpocitologia_atualizada, d$proporcao_mulheres_25_60_a_c_colpoc_atuali),
    ccr_n = function(d) d$contagem_de_utentes_inscritos_com_rastreio_do_cancro_do_colon_e_reto_efetuado,
    ccr_d = function(d) eleg(d$contagem_de_utentes_inscritos_com_rastreio_do_cancro_do_colon_e_reto_efetuado, d$proporcao_utentes_50_75_a_c_rastreio_cancro_cr)
  ))
  x <- rbind(a, b)
  # A mesma ULS com dois nomes no mesmo mês: soma-se (não acontece em sobreposição).
  x <- stats::aggregate(list(valor = x$valor), x[c("ano", "mes", "uni", "medida")], sum)
  x <- x[order(x$medida, x$uni, x$ano, x$mes), ]
  falta <- setdiff(uls$id, unique(x$uni))
  if (length(falta)) stop("ULS sem dados no portal: ", paste(falta, collapse = ", "), call. = FALSE)
  message("CSP: ", length(unique(x$uni)), " ULS, ", min(x$ano), "-", max(x$ano), "; último mês ",
          paste(tapply(sprintf("%d-%02d", x$ano, x$mes), x$medida, max)[c("inscritos", "mama_n")], collapse = " / "))
  escrever_pq(x, "csp", raiz)
  invisible(x)
}

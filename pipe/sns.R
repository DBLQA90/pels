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
#   Cuidados hospitalares (por instituição; as ULS desde 2024):
#   ces_n, ces_d   cesarianas, partos
#   urg_n, urg_d   urgências com triagem verde, azul ou branca, urgências triadas
#   tmrg_n, tmrg_d primeiras consultas hospitalares dentro do TMRG, primeiras
#                  consultas com registo no CTH
#   lic_n, lic_d   inscritos para cirurgia dentro do TMRG, inscritos (stock)
#   anca_n, anca_d fraturas da anca (65+) operadas nas primeiras 48 h, operadas
#   amb_n, amb_d   cirurgias de ambulatório, cirurgias com procedimentos
#                  ambulatorizáveis
# Por ULS, desde janeiro de 2024 (antes os dados são por ACES e centros
# hospitalares, sem correspondência com as ULS). Mensal; os rastreios e os
# hospitalares (menos a lista de inscritos para cirurgia) acumulam ao longo do
# ano civil, por isso só dezembro dá o valor do ano.

API_SNS <- "https://transparencia.sns.gov.pt/api/explore/v2.1/catalog/datasets/"
SNS_UTENTES <- "utentes-inscritos-em-cuidados-de-saude-primarios"
SNS_RASTREIOS <- "rastreios-oncologicos"
# Nomes do portal que diferem dos da geografia (inst/geo/uni.csv).
SNS_NOMES <- c("ULS Gaia/Espinho" = "ULS Vila Nova de Gaia/Espinho",
               "ULS Póvoa Varzim/Vila Conde" = "ULS Póvoa de Varzim/Vila do Conde",
               "ULS Póvoa Varzim/Vila do Conde" = "ULS Póvoa de Varzim/Vila do Conde",
               "ULS Trás-os-Montes Alto Douro" = "ULS Trás-os-Montes e Alto Douro")

# Conjuntos hospitalares: cada um com as suas medidas.
SNS_HOSP <- list(
  "partos-e-cesarianas" = list(ces_n = "no_de_cesarianas", ces_d = "no_de_partos"),
  "atendimentos-em-urgencia-triagem-manchester" = list(
    urg_n = c("no_de_atendimentos_em_urgencia_su_triagem_manchester_verde",
              "no_de_atendimentos_em_urgencia_su_triagem_manchester_azul",
              "no_de_atendimentos_em_urgencia_su_triagem_manchester_branca"),
    urg_d = paste0("no_de_atendimentos_em_urgencia_su_triagem_manchester_",
                   c("vermelha", "laranja", "amarela", "verde", "azul", "branca"))),
  "consultas-em-tempo-real" = list(tmrg_n = "no_primeiras_ce_prestadas_dentro_do_tmrg",
                                   tmrg_d = "no_primeiras_ce_realizadas_com_registo_no_cth"),
  "inscritos-em-lic-dentro-do-tmrg-180-dias" = list(lic_n = "no_de_doentes_inscritos_dentro_do_tmrg_sigic",
                                                    lic_d = "no_de_doentes_inscritos_sigic"),
  "fraturas-da-anca-cirurgias-nas-primeiras-48h" = list(
    anca_n = "no_episodios_utentes_idade_sup_65_anos_com_diag_princ_820_com_cir_realiz_nas_1as_48h_apos_admissao",
    anca_d = "n_episodios_utentes_idade_sup_65_anos_com_diag_princ_820_com_cirurgia_realizada"),
  "cirurgias-em-ambulatorio" = list(amb_n = "no_episodios_cirurgicos_ambulat_com_procedimentos_ambulatorizaveis",
                                    amb_d = "no_episodios_cirurgicos_ambulat_e_intern_com_proced_ambulatorizaveis")
)
# Instituições hospitalares fora das ULS: ficam de fora (os IPO não têm
# população; o Hospital de Cascais é uma PPP, fora da ULS Lisboa Ocidental).
SNS_FORA_ULS <- "^(Instituto Português Oncologia|Hospital de Cascais)"

# Chave para comparar nomes de ULS: sem "Unidade Local de Saúde", sem artigos,
# sem ", EPE", com hífen igual a barra.
chave_uls <- function(x) {
  x <- sub(", *E\\.?P\\.?E\\.?$", "", x)
  x <- sub("^(Unidade Local de Saúde|ULS) +((de|da|do|dos|das) +)?", "", x)
  x <- sub("^Viseu ", "", x)
  tolower(gsub("[-/ ]+", " ", x))
}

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
  # Hospitalares: por instituição, desde 2024.
  chaves <- stats::setNames(uls$id, chave_uls(uls$nome))
  h <- do.call(rbind, lapply(names(SNS_HOSP), function(ds) {
    d <- sns_dataset(ds)
    d <- d[d$tempo >= "2024-01" & !grepl(SNS_FORA_ULS, d$instituicao), ]
    ids <- chaves[chave_uls(d$instituicao)]
    if (anyNA(ids)) stop("Instituição sem ULS em ", ds, ": ", paste(unique(d$instituicao[is.na(ids)]), collapse = "; "), call. = FALSE)
    do.call(rbind, lapply(names(SNS_HOSP[[ds]]), function(m) {
      cols <- SNS_HOSP[[ds]][[m]]
      falta <- setdiff(cols, names(d))
      if (length(falta)) stop("Campos em falta em ", ds, ": ", paste(falta, collapse = ", "), call. = FALSE)
      v <- rowSums(as.data.frame(lapply(d[cols], as.numeric)))
      data.frame(ano = as.integer(substr(d$tempo, 1, 4)), mes = as.integer(substr(d$tempo, 6, 7)),
                 uni = unname(ids), medida = m, valor = v)
    }))
  }))
  x <- rbind(a, b, h)
  # A mesma ULS com dois nomes no mesmo mês: soma-se (não acontece em sobreposição).
  x <- stats::aggregate(list(valor = x$valor), x[c("ano", "mes", "uni", "medida")], sum)
  x <- x[order(x$medida, x$uni, x$ano, x$mes), ]
  falta <- setdiff(uls$id, unique(x$uni))
  if (length(falta)) stop("ULS sem dados no portal: ", paste(falta, collapse = ", "), call. = FALSE)
  message("CSP: ", length(unique(x$uni)), " ULS, ", min(x$ano), "-", max(x$ano), "; último mês ",
          paste(tapply(sprintf("%d-%02d", x$ano, x$mes), x$medida, max)[c("inscritos", "mama_n", "ces_n")], collapse = " / "))
  escrever_pq(x, "csp", raiz)
  invisible(x)
}

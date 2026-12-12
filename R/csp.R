# Cuidados de saúde primários (Portal da Transparência do SNS, por ULS desde
# 2024): utentes sem médico de família, utilização de consultas e rastreios
# oncológicos. Os valores são por ULS: uma unidade só tem valor se for
# exatamente uma união de ULS (a própria ULS, um grupo de ULS, uma região de
# saúde, o Continente); um município ou uma NUTS que corte uma ULS não tem.

IND_CSP <- c("sem_mdf", "consulta_1ano", "rastreio_mama", "rastreio_colo", "rastreio_ccr")
# Medidas de stock (o último mês disponível serve) e acumuladas no ano civil
# (só dezembro).
CSP_MEDIDAS <- list(sem_mdf = c("sem_mdf", "inscritos"), consulta_1ano = c("consultados", "inscritos"),
                    rastreio_mama = c("mama_n", "mama_d"), rastreio_colo = c("colo_n", "colo_d"),
                    rastreio_ccr = c("ccr_n", "ccr_d"))
CSP_ACUMULADO <- c("rastreio_mama", "rastreio_colo", "rastreio_ccr")
RAZAO_CSP <- "os dados dos cuidados de saúde primários são por ULS, e a unidade não é uma união de ULS inteiras"
NOTA_MES <- "Ano ainda em curso: último mês publicado, não dezembro."

# As ULS cuja soma é a unidade, ou nenhuma: todas as ULS que tocam a unidade
# têm de estar dentro dela, e juntas cobri-la.
uls_da_unidade <- function(u) {
  em_cache(paste0("csp:uls:", u), function() {
    p <- geo_pert()
    mem <- split(p$dico, p$uni)
    ids <- geo_uni()$id[geo_uni()$tipo %in% c("uls", "ulsp")]
    # Uma ULS é ela própria (as que partilham municípios tocam-se nesses).
    if (u %in% ids) return(u)
    alvo <- mem[[u]]
    if (is.null(alvo)) return(character(0))
    toca <- ids[vapply(ids, function(k) any(mem[[k]] %in% alvo), logical(1))]
    dentro <- toca[vapply(toca, function(k) all(mem[[k]] %in% alvo), logical(1))]
    if (length(dentro) == 0 || length(dentro) < length(toca) || !setequal(unique(unlist(mem[dentro])), alvo)) return(character(0))
    dentro
  })
}

# Mês de referência de cada ano: dezembro; no ano em curso, o último mês
# publicado (só nas medidas de stock).
mes_csp <- function(id) {
  d <- dados("csp")
  d <- d[d$medida == CSP_MEDIDAS[[id]][1], , drop = FALSE]
  m <- tapply(d$mes, d$ano, max)
  out <- data.frame(ano = as.integer(names(m)), mes = as.integer(m))
  if (id %in% CSP_ACUMULADO) out <- out[out$mes == 12L, , drop = FALSE]
  out
}

calcular_csp <- function(id, unis, anos) {
  d <- dados("csp")
  ref <- mes_csp(id)
  ref <- ref[ref$ano %in% anos, , drop = FALSE]
  med <- CSP_MEDIDAS[[id]]
  linhas <- lapply(anos, function(a) {
    mes <- ref$mes[ref$ano == a]
    out <- data.frame(uni = unis, ano = a, valor = NA_real_, li = NA_real_, ls = NA_real_, num = NA_real_, den = NA_real_,
                      marca = "", razao = "", stringsAsFactors = FALSE)
    if (length(mes) == 0) return(out)
    da <- d[d$ano == a & d$mes == mes, , drop = FALSE]
    for (k in seq_along(unis)) {
      ul <- uls_da_unidade(unis[k])
      if (length(ul) == 0) { out$razao[k] <- RAZAO_CSP; next }
      n <- sum(da$valor[da$medida == med[1] & da$uni %in% ul])
      dd <- sum(da$valor[da$medida == med[2] & da$uni %in% ul])
      out$num[k] <- n; out$den[k] <- dd
      out$valor[k] <- if (dd > 0) n / dd * 100 else NA_real_
      if (mes < 12L) out$marca[k] <- "†"
    }
    out
  })
  do.call(rbind, linhas)
}

# Níveis do mapa de um indicador: os dos cuidados primários só por ULS.
niveis_mapa <- function(id) if (id %in% IND_CSP) NIVEIS_MAPA[NIVEIS_MAPA == "uls"] else NIVEIS_MAPA
nivel_padrao <- function(id) if (id %in% IND_CSP) "uls" else "dentro"

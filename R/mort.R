# Capítulo D (Que saúde temos?): óbitos e mortalidade geral e infantil.
#
# Os óbitos vêm de obitos_ano() (ev.R): por município, com os óbitos sem idade
# publicada já repartidos, ou pelas linhas regionais do INE quando a unidade é
# feita delas. O ano mais recente (só óbitos semanais) existe para Portugal, o
# Continente e as unidades feitas de regiões NUTS II inteiras.

# Óbitos totais e com menos de 1 ano, matrizes unidades x anos.
obitos_matriz <- function(unis, anos, sexo = "HM", modo = "inteiro") {
  tot <- inf <- matrix(NA_real_, length(unis), length(anos), dimnames = list(unis, as.character(anos)))
  for (j in seq_along(anos)) {
    o <- obitos_ano(unis, anos[j], sexo, modo)
    tot[, j] <- rowSums(o$obitos)
    inf[, j] <- ifelse(is.na(tot[, j]) & o$inf == 0, NA_real_, o$inf)
  }
  list(tot = tot, inf = inf)
}

# Antes de 1999 o INE registava os acontecimentos de Odivelas, da Trofa e de
# Vizela (criados em 1998) nos municípios de origem: uma unidade com só um do
# par fica sem valor nesses anos. Devolve, por unidade, se é o caso.
parte_de_par <- function(unis, modo = "inteiro") {
  inteira <- pesos_matriz(unis, "total", NA_integer_, modo_inteiro(modo)) > 0
  out <- rep(FALSE, length(unis))
  for (par in EV_PARES) out <- out | xor(inteira[, par[1]], inteira[, par[2]])
  stats::setNames(out, unis)
}
ULTIMO_ANO_PARES <- 1998L
RAZAO_PARES <- "acontecimentos registados no município de origem (criado em 1998)"

# Soma de cada triénio terminado nos anos pedidos (colunas de m: os anos e os
# dois anteriores).
somar_trienio <- function(m, anos) {
  out <- vapply(anos, function(f) {
    cols <- as.character(f - 2:0)
    if (!all(cols %in% colnames(m))) return(rep(NA_real_, nrow(m)))
    rowSums(m[, cols, drop = FALSE])
  }, numeric(nrow(m)))
  out <- matrix(out, nrow(m), length(anos), dimnames = list(rownames(m), as.character(anos)))
  out
}

# Uma medida da tabela peri (nascimentos e óbitos perinatais e infantis), como
# matriz unidades x anos; os municípios partilhados repartem-se pelos
# nascimentos de cada ano.
componente_peri <- function(medida, unis, anos, modo = "inteiro") {
  x <- agregar("peri", unis, anos, modo, "nasc", function(d) d$medida == medida, valor = "valor")
  matriz_uni_ano(x, unis, anos)
}

# ------------------------------------------------------------------ causas
# Óbitos por causa: a lista sucinta europeia do INE (65 causas, encaixadas:
# os capítulos contêm as causas que os seguem). Um ficheiro por causa
# (obit_cNN), só com as células com óbitos, por sexo (H, M).

causas <- function() em_cache("cat:causas", function() ler_csv_inst("geo", "causas.csv"))
nome_causa <- function(k) causas()$nome[match(k, causas()$causa)]

# Os capítulos da CID-10 na lista sucinta (grandes grupos de causas).
CAUSAS_CAPITULOS <- c("01", "06", "25", "26", "28", "31", "33", "37", "42", "45", "46", "48", "50", "51", "52", "55", "58")

dados_causa <- function(k) {
  em_cache(paste0("causa:", k), function() {
    f <- file.path(pasta_dados(), paste0("obit_c", k, ".parquet"))
    if (!file.exists(f)) return(data.frame(ano = integer(0), geo = character(0), sexo = character(0),
                                           idade = integer(0), obitos = numeric(0)))
    as.data.frame(nanoparquet::read_parquet(f))
  })
}

# Anos com óbitos por causa: os da causa mais frequente (tumores).
anos_causa <- function() em_cache("causa:anos", function() sort(unique(dados_causa("06")$ano)))

# Linhas de um ano e sexo; ambos os sexos é a soma.
linhas_causa <- function(k, ano, sexo) {
  if (sexo == "HM") return(linhas_anos(causa_hm(k), ano, paste0("causa_hm:", k)))
  d <- linhas_anos(dados_causa(k), ano, paste0("causa:", k))
  d[d$sexo == sexo, , drop = FALSE]
}

# Ambos os sexos de uma causa, somados uma vez por sessão (a mortalidade
# evitável soma 33 causas, e cada uma era somada de novo em cada ano).
causa_hm <- function(k) {
  em_cache(paste0("causa_hm:", k), function() {
    d <- dados_causa(k)
    if (nrow(d) == 0) return(d)
    # Como aggregate(): as linhas sem ano, local ou idade ficam de fora.
    d <- linhas_df(d, which(!is.na(d$ano) & !is.na(d$geo) & !is.na(d$idade)))
    chave <- paste(d$ano, d$geo, d$idade, sep = "\r")
    s <- rowsum(d$obitos, chave, reorder = FALSE)
    x <- linhas_df(d[c("ano", "geo", "idade")], which(!duplicated(chave)))
    x$obitos <- s[match(chave[!duplicated(chave)], rownames(s)), 1]
    x$sexo <- "HM"
    x[c("ano", "geo", "sexo", "idade", "obitos")]
  })
}

esp_causa <- function(k, sexo) em_cache(paste0("esp_causa:", k, ":", sexo), function() esp_causa_(k, sexo))

esp_causa_ <- function(k, sexo) {
  e <- dados("obit_causa_esp")
  e <- e[e$causa == k, , drop = FALSE]
  if (sexo != "HM" || nrow(e) == 0) return(e)
  x <- stats::aggregate(list(esp = e$esp), e[c("ano", "geo")], sum)
  x$sexo <- "HM"
  x
}

# Óbitos de um conjunto de causas (somadas), por grupo etário: lista de
# matrizes unidades x grupos, uma por ano, e os espalhados.
obitos_causas <- function(unis, anos, sexo, modo, ks) {
  lapply(stats::setNames(anos, anos), function(a) {
    partes <- lapply(ks, function(k) obitos_ano(unis, a, sexo, modo, causa = k))
    list(obitos = Reduce(`+`, lapply(partes, `[[`, "obitos")), esp = Reduce(`+`, lapply(partes, `[[`, "esp")))
  })
}

# ------------------------------------------------- taxas padronizadas e AVPP
# População-padrão europeia de 2013 nos grupos de cinco anos (0-4 junta 0 e
# 1-4; 85+ junta 85-89, 90-94 e 95+).
ESP2013 <- c(5000, 5500, 5500, 5500, 6000, 6000, 6500, 7000, 7000, 7000, 7000, 6500, 6000, 5500, 5000, 4000, 2500, 2500)
names(ESP2013) <- seq(0L, 85L, by = 5L)
POUCOS_OBITOS <- 10
NOTA_POUCOS <- "Menos de 10 óbitos no triénio: taxa instável."

# Mortalidade evitável (Eurostat/OCDE, revisão de 2019) na lista sucinta, por
# código: só as rubricas que correspondem a um grupo sem ambiguidade (ficam de
# fora, por não se poderem repartir, as doenças isquémicas do coração e
# cérebro-vasculares, os tumores do estômago, do ovário e linfáticos e as
# hepatites virais). As doenças crónicas das vias aéreas inferiores (40)
# contêm a asma (41): a asma é tratável, o resto prevenível, por isso a parte
# prevenível desconta a 41. É um limite inferior, não uma reprodução dos
# valores do Eurostat.
EVITAVEL <- list(
  prevenivel = c("04", "08", "09", "13", "15", "16", "23", "29", "30", "40", "44", "60", "61", "62", "63", "64"),
  tratavel = c("02", "03", "32", "11", "12", "17", "18", "22", "27", "38", "39", "41", "43", "49", "50", "51", "52")
)
# Mortalidade prematura relacionada com o tabaco e com o álcool: listas
# restritas de causas da lista sucinta com relação forte e direta com cada
# consumo (decisão de 2026-12-13). São óbitos "relacionados com", não
# "atribuíveis a": sem frações atribuíveis nem prevalências de consumo por
# município não há como separar a parte devida ao consumo. A 44 (doenças
# crónicas do fígado) inclui as não alcoólicas: a lista não as separa.
RELACIONADAS <- list(
  tabaco = c("08", "09", "15", "23", "40"),
  alcool = c("29", "44")
)

GRUPOS_EVITAVEL <- c("Evitável (total)" = "evitavel", "Prevenível" = "prevenivel", "Tratável" = "tratavel")

# Óbitos por grupo etário de uma escolha de causa: "TLES" (todas, a tabela
# obit), um código da lista sucinta, "outras" (todas menos os capítulos) ou um
# grupo da mortalidade evitável. Lista por ano de list(obitos, esp).
obitos_escolha <- function(unis, anos, sexo, modo, causa) {
  todas <- function() lapply(stats::setNames(anos, anos), function(a) obitos_ano(unis, a, sexo, modo))
  soma <- function(ks, menos = character(0)) {
    mais <- obitos_causas(unis, anos, sexo, modo, ks)
    if (length(menos) == 0) return(mais)
    m <- obitos_causas(unis, anos, sexo, modo, menos)
    Map(function(p, q) list(obitos = p$obitos - q$obitos, esp = p$esp - q$esp), mais, m)
  }
  if (identical(causa, "TLES")) return(todas())
  # Só os anos com óbitos por causa.
  anos_ok <- intersect(anos, anos_causa())
  vazio <- function() list(obitos = matrix(NA_real_, length(unis), length(EV_IDADES)), esp = rep(NA_real_, length(unis)))
  out <- lapply(stats::setNames(anos, anos), function(a) vazio())
  if (length(anos_ok) == 0) return(out)
  anos_bak <- anos; anos <- anos_ok
  r <- switch(causa,
              outras = {
                t <- todas(); c_ <- soma(CAUSAS_CAPITULOS)
                Map(function(p, q) list(obitos = p$obitos - q$obitos, esp = p$esp - q$esp), t, c_)
              },
              prevenivel = soma(EVITAVEL$prevenivel, menos = "41"),
              tratavel = soma(EVITAVEL$tratavel),
              evitavel = soma(c(EVITAVEL$prevenivel, EVITAVEL$tratavel), menos = "41"),
              tabaco = soma(RELACIONADAS$tabaco),
              alcool = soma(RELACIONADAS$alcool),
              soma(causa))
  out[as.character(anos_ok)] <- r
  out
}

# Taxa padronizada pela idade (método direto, população-padrão europeia 2013),
# por 100 000, do triénio terminado em cada ano, com o intervalo de Dobson.
# `ate` limita as idades (75: menos de 75 anos, padrão restrito a essas idades).
# `desde` e `ate`: as idades do intervalo [desde, ate[ (grupos quinquenais inteiros).
taxa_padronizada <- function(unis, anos, sexo, modo, causa, ate = Inf, conf = 0.95, base2020 = BASE_2020_PADRAO, janela = 3L, desde = 0L) {
  tri <- sort(unique(unlist(lapply(anos, function(f) f - seq_len(janela) + 1L))))
  ob <- obitos_escolha(unis, tri, sexo, modo, causa)
  ap <- anos_pessoa(unis, tri, sexo, modo, base2020)
  grupos <- which(EV_IDADES >= desde & (EV_IDADES + 5L <= ate | is.infinite(ate)))
  w <- ESP2013[grupos] / sum(ESP2013[grupos])
  linhas <- lapply(anos, function(f) {
    j <- as.character(f - seq_len(janela) + 1L)
    d <- Reduce(`+`, lapply(ob[j], `[[`, "obitos"))[, grupos, drop = FALSE]
    e <- Reduce(`+`, lapply(ob[j], `[[`, "esp"))
    p <- Reduce(`+`, ap[j])[, grupos, drop = FALSE]
    # Grupo sem população nem óbitos: taxa 0; com óbitos e sem população, sem valor.
    taxa <- ifelse(p > 0, d / p, ifelse(d == 0, 0, NA_real_))
    sem_pop <- rowSums(p <= 0 & d > 0, na.rm = TRUE) > 0
    dsr <- as.numeric(taxa %*% w) * 1e5
    o <- rowSums(d)
    var <- as.numeric(ifelse(p > 0, d / p^2, 0) %*% w^2) * 1e10
    ic <- ic_poisson(o, conf)
    fator <- ifelse(o > 0, sqrt(var / o), 0)
    li <- dsr + fator * (ic$li - o); ls <- dsr + fator * (ic$ls - o)
    parte_esp <- ifelse(o > 0, pmax(e, 0) / o, 0)
    data.frame(uni = unis, ano = f, valor = dsr, li = pmax(li, 0), ls = ls, num = o, den = rowSums(p),
               marca = ifelse(parte_esp > EV_ESPALHADOS_MARCA, "‡", ifelse(o < POUCOS_OBITOS, "*", "")),
               razao = ifelse(parte_esp > EV_ESPALHADOS_SUPRIME, "mais de 25% dos óbitos do triénio sem idade publicada por município",
                              ifelse(sem_pop, "óbitos num grupo etário sem população estimada", "")),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, linhas)
  sup <- nzchar(out$razao) | !is.finite(out$valor)
  out$valor[sup] <- NA_real_; out$li[sup] <- NA_real_; out$ls[sup] <- NA_real_
  out$marca[sup] <- ""
  out
}

# Anos potenciais de vida perdidos antes dos 70 anos, por 100 000 habitantes
# com menos de 70, no triénio: óbitos de cada grupo x (70 - meio do grupo).
avpp <- function(unis, anos, sexo, modo, causa, base2020 = BASE_2020_PADRAO, janela = 3L) {
  tri <- sort(unique(unlist(lapply(anos, function(f) f - seq_len(janela) + 1L))))
  ob <- obitos_escolha(unis, tri, sexo, modo, causa)
  ap <- anos_pessoa(unis, tri, sexo, modo, base2020)
  grupos <- which(EV_IDADES + 5L <= 70L)
  perdidos <- 70 - (EV_IDADES[grupos] + 2.5)
  linhas <- lapply(anos, function(f) {
    j <- as.character(f - seq_len(janela) + 1L)
    d <- Reduce(`+`, lapply(ob[j], `[[`, "obitos"))[, grupos, drop = FALSE]
    p <- Reduce(`+`, ap[j])[, grupos, drop = FALSE]
    anos_perdidos <- as.numeric(d %*% perdidos)
    data.frame(uni = unis, ano = f, valor = ifelse(rowSums(p) > 0, anos_perdidos / rowSums(p) * 1e5, NA_real_),
               li = NA_real_, ls = NA_real_, num = anos_perdidos, den = rowSums(p),
               marca = ifelse(rowSums(d) < POUCOS_OBITOS, "*", ""), stringsAsFactors = FALSE)
  })
  do.call(rbind, linhas)
}

# Mortalidade proporcional: óbitos da escolha / todos os óbitos, no triénio
# (`ate`: só os óbitos com menos de 75 anos).
mort_proporcional <- function(unis, anos, modo, causa, ate = Inf, conf = 0.95, janela = 3L) {
  tri <- sort(unique(unlist(lapply(anos, function(f) f - seq_len(janela) + 1L))))
  ob <- obitos_escolha(unis, tri, "HM", modo, causa)
  todos <- obitos_escolha(unis, tri, "HM", modo, "TLES")
  grupos <- which(EV_IDADES + 5L <= ate | is.infinite(ate))
  linhas <- lapply(anos, function(f) {
    j <- as.character(f - seq_len(janela) + 1L)
    n <- rowSums(Reduce(`+`, lapply(ob[j], `[[`, "obitos"))[, grupos, drop = FALSE])
    d <- rowSums(Reduce(`+`, lapply(todos[j], `[[`, "obitos"))[, grupos, drop = FALSE])
    ic <- ic_binomial(n, d, conf)
    data.frame(uni = unis, ano = f, valor = razao(n, d, 100), li = ic$li, ls = ic$ls, num = n, den = d,
               marca = "", stringsAsFactors = FALSE)
  })
  do.call(rbind, linhas)
}

# Escolhas de causa de cada indicador, para a barra do bloco.
causas_ind <- function(id) {
  lista <- stats::setNames(causas()$causa, paste0(causas()$causa, " ", causas()$nome))
  switch(id,
         tmp = , tmp75 = , tmp65 = , tmp65m = , avpp = c("Todas as causas" = "TLES", lista),
         mort_prop = , mort_prop75 = c(stats::setNames(CAUSAS_CAPITULOS, nome_causa(CAUSAS_CAPITULOS)), "Outras causas" = "outras"),
         evitavel = GRUPOS_EVITAVEL,
         escolhas_ctx(id))
}
causa_padrao <- function(id) causas_ind(id)[[1]]

# Nome da escolha de causa, para subtítulos e notas (NULL se o indicador não
# tem escolha).
rotulo_causa <- function(id, causa) {
  ops <- causas_ind(id)
  if (is.null(ops)) return(NULL)
  causa <- causa %||% causa_padrao(id)
  nm <- names(ops)[match(causa, ops)]
  sub("^[0-9]{2} ", "", nm)
}

# Marcas nos valores e o que querem dizer.
NOTAS_MARCA <- c("‡" = "Mais de 2% dos óbitos do triénio sem idade publicada por município: repartidos pela estrutura etária dos restantes.",
                 "*" = NOTA_POUCOS, "†" = "Ano ainda em curso: último mês publicado, não dezembro.",
                 "≈" = paste("Inclui valores que o INE ocultou por segredo estatístico, estimados: um município recuperado do total do",
                             "Continente (ou das regiões autónomas) menos os publicados; setores ocultos repartidos na proporção",
                             "da NUTS III (marcado quando pesam mais de 1%)."))
notas_marca <- function(x) {
  m <- unique(x$marca %||% character(0))
  m <- intersect(names(NOTAS_MARCA), m[nzchar(m)])
  if (length(m) == 0) return(NULL)
  paste(m, NOTAS_MARCA[m])
}

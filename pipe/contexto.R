# Contexto socioeconómico (capítulo B), do INE. Escreve inst/dados/contexto.parquet:
#   ano, geo, medida, valor
# Só componentes aditivos (contagens, toneladas, somas de valores), para que
# qualquer unidade seja uma soma exata dos municípios; as médias e os índices
# guardam-se como numerador e peso:
#   rsi                      beneficiários do rendimento social de inserção
#   pens, pens_valor         pensionistas; pensionistas x pensão média anual
#   res_total, res_sel       resíduos urbanos recolhidos; recolha seletiva (t)
#   pc_quota, pc_peso        poder de compra: percentagem do total nacional; essa
#                            percentagem / índice per capita x 100 (a parte da
#                            população que o INE usou), pelo que o índice de uma
#                            unidade é soma(quota) / soma(peso) x 100
#   emp_total, emp_prim, emp_sec, emp_ter
#                            trabalhadores por conta de outrem, total e por setor
#                            (local de trabalho; Quadros de Pessoal)
#   emp_estim                trabalhadores repartidos por setores que o INE
#                            ocultou (segredo estatístico; ver estimar_setores)
#   emp_rec, ganho_rec       valores ocultados de um município, recuperados do
#                            total do Continente (ou de Portugal menos o
#                            Continente) menos os municípios publicados
#   ganho_valor              trabalhadores x ganho médio mensal
#   esc_total, esc_basico, esc_secund, esc_super
#                            Censos: população com nível completo (total e por
#                            nível); sem nível = população do censo - esc_total
#   analf                    Censos: analfabetos com 10 e mais anos (a taxa
#                            publicada x a população de 10 e mais anos)
# geo é o DICO, "pt" ou "pt1". Em cada ano, a edição mais recente que o cobre.
# Um município sem linha numa medida que o INE publica para todos (resíduos,
# pensões, poder de compra, trabalhadores, ganho) não foi publicado: a
# aplicação deixa sem valor as unidades que o contêm.

source(file.path("pipe", "ine.R"))

CONTEXTO <- list(
  rsi = list(ed = c("0004299", "0008251", "0013417")),
  pens = list(ed = c("0004294", "0010271", "0013395", "0014534")),
  pens_media = list(ed = c("0004149", "0010266", "0013398", "0014532")),
  residuos = list(ed = c("0000482", "0009612", "0012769"), alvo = "seletiva|selectiva|indiferenciada"),
  pc_indice = list(ed = c("0001354", "0008614", "0014580")),
  pc_quota = list(ed = c("0001355", "0008615", "0014581")),
  ganho = list(ed = c("0009047", "0012656")),
  emp = list(ed = c("0010378", "0012648"), alvo = "Agricultura|Indústria|Serviços"),
  escolaridade = list(ed = "0014380", alvo = "Nenhum|Primário|Básico|Secundário|Pós-secundário|Superior|Médio"),
  analfabetismo = list(ed = "0014375")
)

# Ano -> edição: a mais recente que cobre o ano.
edicao_por_ano <- function(ed) {
  plano <- list()
  for (i in ed) for (a in ine_anos(i)) plano[[as.character(a)]] <- i
  data.frame(ano = as.integer(names(plano)), ind = unlist(plano), row.names = NULL)
}

construir_contexto <- function(raiz = ".", renovar_desde = Inf) {
  mun <- utils::read.csv(file.path(raiz, "inst", "geo", "mun.csv"), encoding = "UTF-8", colClasses = "character")
  dicos <- mun$dico
  rot <- c(dicos, "pt", "pt1")
  brutos <- list()
  for (k in names(CONTEXTO)) {
    pl <- edicao_por_ano(CONTEXTO[[k]]$ed)
    pl <- pl[pl$ano >= 1991, ]
    brutos[[k]] <- do.call(rbind, lapply(seq_len(nrow(pl)), function(j) {
      a <- pl$ano[j]
      r <- medida_ano(pl$ind[j], a, alvo = CONTEXTO[[k]]$alvo, renovar = a >= renovar_desde)
      r$geo <- geo_ine(r$geocod, dicos)
      r <- r[r$geo %in% rot & !is.na(r$valor), ]
      if (nrow(r) == 0) return(NULL)
      data.frame(ano = as.integer(a), geo = r$geo, categoria = r$categoria, valor = as.numeric(r$valor), ind = pl$ind[j])
    }))
    b <- brutos[[k]]
    message(k, ": ", if (is.null(b)) "sem dados" else paste0(min(b$ano), "-", max(b$ano), " (", paste(unique(b$ind), collapse = ", "), ")"))
  }
  tot <- function(k) {
    b <- brutos[[k]]
    b <- b[b$categoria %in% c("Total", ROTULOS_TOTAL), ]
    stats::aggregate(valor ~ ano + geo, data = b, FUN = sum)
  }
  med <- function(x, nome) if (is.null(x) || nrow(x) == 0) NULL else data.frame(ano = x$ano, geo = x$geo, medida = nome, valor = x$valor)
  chave <- function(x) paste(x$ano, x$geo)
  out <- list(med(tot("rsi"), "rsi"))

  # Pensões: a média não é aditiva; guarda-se pensionistas x média.
  p <- tot("pens"); m <- tot("pens_media")
  p2 <- merge(p, m, by = c("ano", "geo"), suffixes = c("", ".m"))
  out <- c(out, list(med(p, "pens"), med(transform(p2, valor = valor * valor.m)[c("ano", "geo", "valor")], "pens_valor")))

  # Resíduos: total e recolha seletiva.
  r <- brutos$residuos
  out <- c(out, list(med(tot("residuos"), "res_total"),
                     med(stats::aggregate(valor ~ ano + geo, data = r[grepl("sele[c]?tiva", r$categoria, ignore.case = TRUE), ], FUN = sum), "res_sel")))

  # Poder de compra: quota e peso (quota / índice x 100).
  q <- merge(tot("pc_quota"), tot("pc_indice"), by = c("ano", "geo"), suffixes = c("", ".i"))
  q <- q[q$valor.i > 0, ]
  out <- c(out, list(med(q[c("ano", "geo", "valor")], "pc_quota"), med(transform(q, valor = valor / valor.i * 100)[c("ano", "geo", "valor")], "pc_peso")))

  # Trabalhadores por setor e ganho médio.
  e <- brutos$emp
  setor <- function(re) stats::aggregate(valor ~ ano + geo, data = e[grepl(re, e$categoria), ], FUN = sum)
  emp <- Reduce(function(x, y) merge(x, y, by = c("ano", "geo"), all = TRUE),
                list(stats::setNames(tot("emp"), c("ano", "geo", "emp_total")),
                     stats::setNames(setor("^Agricultura"), c("ano", "geo", "emp_prim")),
                     stats::setNames(setor("^Indústria"), c("ano", "geo", "emp_sec")),
                     stats::setNames(setor("^Serviços"), c("ano", "geo", "emp_ter"))))
  for (s in c("emp_prim", "emp_sec", "emp_ter")) emp[[s]][is.na(emp[[s]])] <- 0
  g <- tot("ganho")
  emp$ganho_valor <- g$valor[match(chave(emp), chave(g))] * emp$emp_total
  emp <- recuperar_ocultos(emp, dicos, c("emp_total", "ganho_valor"), c("emp_rec", "ganho_rec"))
  emp <- estimar_setores(emp, mun)
  for (s in c("emp_total", "emp_prim", "emp_sec", "emp_ter", "emp_estim", "emp_rec", "ganho_valor", "ganho_rec")) {
    x <- emp[!is.na(emp[[s]]) & (emp[[s]] != 0 | !s %in% c("emp_estim", "emp_rec", "ganho_rec")), c("ano", "geo", s)]
    out[[length(out) + 1]] <- med(stats::setNames(x, c("ano", "geo", "valor")), s)
  }

  # Censos: escolaridade (níveis completos) e analfabetismo.
  es <- brutos$escolaridade
  nivel <- function(re) stats::aggregate(valor ~ ano + geo, data = es[grepl(re, es$categoria), ], FUN = sum)
  out <- c(out, list(med(tot("escolaridade"), "esc_total"), med(nivel("Básico|Primário"), "esc_basico"),
                     med(nivel("^Secundário|Pós-secundário"), "esc_secund"), med(nivel("Superior|Médio"), "esc_super")))
  censo <- as.data.frame(nanoparquet::read_parquet(file.path(raiz, "inst", "dados", "censo.parquet")))
  p10 <- stats::aggregate(pop ~ ano + geo, data = censo[!is.na(censo$idade) & censo$idade >= 10, ], FUN = sum)
  t <- tot("analfabetismo")
  t$valor <- t$valor / 100 * p10$pop[match(chave(t), chave(p10))]
  out <- c(out, list(med(t[!is.na(t$valor), ], "analf")))

  x <- do.call(rbind, out)
  x <- x[order(x$medida, x$ano, x$geo), ]
  rownames(x) <- NULL
  # Verificações: nada negativo; os setores não excedem o total.
  stopifnot(all(x$valor >= 0))
  w <- stats::reshape(x[x$medida %in% c("emp_total", "emp_prim", "emp_sec", "emp_ter"), ], idvar = c("ano", "geo"),
                      timevar = "medida", direction = "wide")
  dif <- w$valor.emp_total - rowSums(w[c("valor.emp_prim", "valor.emp_sec", "valor.emp_ter")], na.rm = TRUE)
  message("Setores: maior diferença para o total ", round(max(abs(dif), na.rm = TRUE)))
  ult <- tapply(x$ano, x$medida, max)
  message("Último ano: ", paste(names(ult), ult, collapse = ", "))
  escrever_pq(x, "contexto", raiz)
  invisible(x)
}

# Valores que o INE ocultou para um município, recuperados dos totais
# publicados: o Continente menos os municípios do Continente publicados; Portugal
# menos o Continente para as regiões autónomas. Só quando falta um município no
# grupo (com mais, ficam em falta). Medido nos anos sem ocultação: os municípios
# do Continente somam exatamente o Continente nos trabalhadores e a menos de
# 0,005% no ganho. Não nas pensões nem nos resíduos, cujos totais também deixam
# de fora os municípios ocultados.
recuperar_ocultos <- function(x, dicos, colunas, marcas) {
  cont <- dicos[as.integer(substr(dicos, 1, 2)) <= 18L]
  for (mm in marcas) x[[mm]] <- 0
  for (a in unique(x$ano)) {
    for (k in seq_along(colunas)) {
      col <- colunas[k]
      xa <- x[x$ano == a, ]
      pub <- function(g) { v <- xa[[col]][xa$geo == g]; if (length(v)) v else NA_real_ }
      grupos <- list(list(m = cont, total = pub("pt1")), list(m = setdiff(dicos, cont), total = pub("pt") - pub("pt1")))
      for (gr in grupos) {
        tem <- xa$geo[xa$geo %in% gr$m & is.finite(xa[[col]])]
        falta <- setdiff(gr$m, tem)
        if (length(falta) != 1 || !is.finite(gr$total)) next
        resto <- gr$total - sum(xa[[col]][xa$geo %in% tem])
        if (resto <= 0) next
        i <- which(x$ano == a & x$geo == falta)
        if (length(i) == 0) {
          novo <- x[1, ]
          novo[] <- lapply(novo, function(v) v[NA_integer_])
          novo$ano <- a; novo$geo <- falta
          novo[c("emp_prim", "emp_sec", "emp_ter", marcas)] <- 0
          x <- rbind(x, novo); i <- nrow(x)
        }
        x[[col]][i] <- resto
        x[[marcas[k]]][i] <- resto
        message("  ", col, " ", a, ": ", falta, " recuperado do total (", round(resto), ")")
      }
    }
  }
  x
}

# O INE oculta células de setor por segredo estatístico, sempre duas das três,
# que chegam em branco: o município ficaria com todos os trabalhadores no setor
# publicado. O resto (total menos os setores publicados) reparte-se pelos
# setores ocultos na proporção que têm no resto da NUTS III nesse ano (em
# Portugal, se a NUTS III não tiver nenhum completo); fica em emp_estim, para a
# aplicação marcar as unidades em que pesa mais de 1%.
estimar_setores <- function(x, mun) {
  s <- c("emp_prim", "emp_sec", "emp_ter")
  x$emp_estim <- 0
  municipal <- x$geo %in% mun$dico
  pub <- as.matrix(x[s])
  falta <- x$emp_total - rowSums(pub)
  oculto <- municipal & is.finite(falta) & falta > 0.5 & rowSums(pub <= 0) >= 1
  completo <- municipal & is.finite(falta) & !oculto
  n3 <- mun$n3_24[match(x$geo, mun$dico)]
  for (i in which(oculto)) {
    ref <- completo & x$ano == x$ano[i] & !is.na(n3) & n3 == n3[i]
    if (!any(ref)) ref <- completo & x$ano == x$ano[i]
    em_falta <- pub[i, ] <= 0
    w <- colSums(pub[ref, , drop = FALSE])[em_falta]
    if (sum(w) <= 0) w[] <- 1
    pub[i, em_falta] <- falta[i] * w / sum(w)
    x$emp_estim[i] <- falta[i]
  }
  x[s] <- pub
  x
}

# Geografia do pels, a partir do pacote geopt (CRAN; CAOP da DGT, NUTS e
# geografia da saúde). Escreve:
#   inst/geo/mun.csv    municípios (DICO) e as suas regiões
#   inst/geo/uni.csv    todas as unidades (id curto, tipo, nome)
#   inst/geo/pert.csv   pertença inteira de cada unidade aos municípios
#   inst/geo/freg.csv   freguesias dos municípios repartidos entre ULS
#
# Os ids são permanentes: lidos do uni.csv anterior quando existe, por tipo e
# nome; uma unidade nova recebe o id seguinte livre. Os municípios são
# identificados pelo DICO, igual em todas as versões NUTS.
#
# Fontes, todas do geopt:
#   pt_registry      freguesias e municípios (CAOP 2025)
#   pt_nuts_codes    NUTS 2013 e 2024 de cada município; o código do INE é o
#                    da Eurostat sem o "PT" (PT16D -> 16D)
#   pt_health_codes  ULS e região de saúde de cada freguesia (versão 2024)
#
# Decisões que não vêm das fontes (confirmadas pelo responsável):
#   - Lomba (Gondomar) pertence à ULS Vila Nova de Gaia/Espinho, mas é uma parte
#     tão pequena (0,8% dos residentes) que essa ULS não leva Gondomar inteiro
#     no modo "município inteiro": entra só pela ponderação por freguesias.
#   - Os nomes das ULS são os do documento de apoio ao planeamento do PNS 2030
#     (NOMES_ULS), não os do geopt, para os ids e os nomes não mudarem.

source(file.path("pipe", "ine.R"))
suppressMessages(library(geopt))

# Partes de município que não levam o município inteiro: ULS e DICO.
PARTES_PEQUENAS <- data.frame(uls = "ULS Vila Nova de Gaia/Espinho", dico = "1304")

# DICO -> nome do INE, onde a CAOP escreve outro.
NOMES_MUN <- c("4501" = "Calheta (R.A.A.)", "3101" = "Calheta (R.A.M.)", "4302" = "Vila da Praia da Vitória")

# Nome no geopt -> nome no pels.
NOMES_ULS <- c(
  "ULS Almada-Seixal" = "ULS Almada/Seixal",
  "ULS Loures-Odivelas" = "ULS Loures/Odivelas",
  "ULS Dão-Lafões" = "ULS Viseu Dão-Lafões"
)

construir_geo <- function(raiz = ".") {
  # ------------------------------------------------------------ municípios
  reg <- pt_registry[pt_registry$admin_vintage == "2025", ]
  m <- unique(reg[, c("dtmn", "municipio")])
  stopifnot(nrow(m) == 308, !anyDuplicated(m$dtmn))
  n24 <- pt_nuts_codes[pt_nuts_codes$nuts_vintage == "2024", ]
  n13 <- pt_nuts_codes[pt_nuts_codes$nuts_vintage == "2013", ]
  i24 <- match(m$dtmn, n24$dtmn)
  i13 <- match(m$dtmn, n13$dtmn)
  stopifnot(!anyNA(i24), !anyNA(i13))
  cod <- function(x) sub("^PT", "", x)
  mun <- data.frame(
    dico = m$dtmn,
    nome = m$municipio,
    n1 = c(PT1 = "pt1", PT2 = "pt2", PT3 = "pt3")[n24$nuts1_cod[i24]],
    n2_24 = cod(n24$nuts2_cod[i24]), n3_24 = cod(n24$nuts3_cod[i24]),
    n2_24_nome = n24$nuts2[i24], n3_24_nome = n24$nuts3[i24],
    n2_13 = cod(n13$nuts2_cod[i13]), n3_13 = cod(n13$nuts3_cod[i13]),
    n2_13_nome = n13$nuts2[i13], n3_13_nome = n13$nuts3[i13],
    stringsAsFactors = FALSE
  )
  # Os nomes são os do INE, que distingue os repetidos pela região; a CAOP
  # escreve "Calheta de São Jorge", "Calheta" e "Praia da Vitória".
  mun$nome[mun$dico %in% names(NOMES_MUN)] <- NOMES_MUN[mun$dico[mun$dico %in% names(NOMES_MUN)]]
  rep_nome <- mun$nome %in% mun$nome[duplicated(mun$nome)]
  mun$nome[rep_nome & mun$n1 == "pt2"] <- paste(mun$nome[rep_nome & mun$n1 == "pt2"], "(R.A.A.)")
  mun$nome[rep_nome & mun$n1 == "pt3"] <- paste(mun$nome[rep_nome & mun$n1 == "pt3"], "(R.A.M.)")
  stopifnot(!anyDuplicated(mun$nome), !anyNA(mun$n1))

  # Região-plano (CCDR): NUTS II 2024, com LVT = Grande Lisboa + Península de
  # Setúbal + Oeste e Vale do Tejo. As regiões autónomas não têm região-plano.
  mun$rp <- unname(c("11" = "rp1", "19" = "rp2", "1A" = "rp3", "1B" = "rp3", "1D" = "rp3",
                     "1C" = "rp4", "15" = "rp5")[mun$n2_24])

  # Saúde: ULS e região de saúde (antigas ARS) por freguesia.
  hc <- pt_health_codes[pt_health_codes$health_vintage == "2024" & pt_health_codes$scheme == "uls", ]
  hc$dico <- substr(hc$dtmnfr, 1, 4)
  hc <- hc[grepl("^ULS ", hc$unit), ]
  hc$uls <- ifelse(hc$unit %in% names(NOMES_ULS), NOMES_ULS[hc$unit], hc$unit)
  # A região de saúde de um município é a da sua ULS (a região da maioria das
  # freguesias da ULS), como no documento do PNS: Vila de Rei é Centro na
  # geografia das antigas ARS, mas pertence à ULS do Médio Tejo, de LVT.
  ars_de <- c(Norte = "ars1", Centro = "ars2", LVT = "ars3", Alentejo = "ars4", Algarve = "ars5")
  stopifnot(all(hc$reg_saude %in% names(ars_de)))
  t_rs <- table(hc$uls, hc$reg_saude)
  rs_uls <- setNames(colnames(t_rs)[max.col(t_rs, ties.method = "first")], rownames(t_rs))
  inteira <- !paste(hc$uls, hc$dico) %in% paste(PARTES_PEQUENAS$uls, PARTES_PEQUENAS$dico)
  rs <- unique(data.frame(dico = hc$dico[inteira], rs = unname(rs_uls[hc$uls[inteira]])))
  stopifnot(!anyDuplicated(rs$dico))
  mun$ars <- unname(ars_de[rs$rs[match(mun$dico, rs$dico)]])
  stopifnot(all(is.na(mun$ars) == (mun$n1 != "pt1")))

  # ------------------------------------------------------------ ULS
  # Pares ULS-município; um par é "inteiro" salvo as partes pequenas.
  pares <- unique(hc[, c("uls", "dico")])
  pares$inteiro <- !paste(pares$uls, pares$dico) %in% paste(PARTES_PEQUENAS$uls, PARTES_PEQUENAS$dico)
  inteiros <- pares[pares$inteiro, ]
  repartidos <- unique(inteiros$dico[duplicated(inteiros$dico)])
  tocam <- sort(unique(inteiros$uls[inteiros$dico %in% repartidos]))
  # Grupos: as menores uniões de ULS que só têm municípios inteiros.
  grupos <- list()
  falta <- tocam
  while (length(falta) > 0) {
    g <- falta[[1]]
    repeat {
      ms <- inteiros$dico[inteiros$uls %in% g]
      mais <- setdiff(unique(inteiros$uls[inteiros$dico %in% intersect(ms, repartidos)]), g)
      if (length(mais) == 0) break
      g <- c(g, mais)
    }
    grupos[[length(grupos) + 1]] <- sort(g)
    falta <- setdiff(falta, g)
  }
  nome_grupo <- function(g) paste0("ULS ", paste(sub("^ULS ", "", g), collapse = " + "))
  todas_uls <- sort(unique(inteiros$uls))

  # Freguesias dos municípios repartidos (incluindo as partes pequenas).
  freg_mun <- unique(c(repartidos, PARTES_PEQUENAS$dico))
  freg <- hc[hc$dico %in% freg_mun, c("dtmnfr", "dico", "uls")]
  freg$freguesia <- reg$freguesia[match(freg$dtmnfr, reg$dtmnfr)]
  freg$inteiro <- !paste(freg$uls, freg$dico) %in% paste(PARTES_PEQUENAS$uls, PARTES_PEQUENAS$dico)

  # ------------------------------------------------------------ unidades
  rp_nomes <- c(rp1 = "Norte", rp2 = "Centro", rp3 = "Lisboa e Vale do Tejo", rp4 = "Alentejo", rp5 = "Algarve")
  ars_nomes <- c(ars1 = "ARS Norte", ars2 = "ARS Centro", ars3 = "ARS Lisboa e Vale do Tejo",
                 ars4 = "ARS Alentejo", ars5 = "ARS Algarve")
  uni <- rbind(
    data.frame(id = paste0("m", mun$dico), tipo = "mun", nome = mun$nome),
    data.frame(id = NA, tipo = ifelse(todas_uls %in% tocam, "ulsp", "uls"), nome = todas_uls),
    data.frame(id = NA, tipo = "ulsg", nome = vapply(grupos, nome_grupo, "")),
    unique(data.frame(id = paste0("n3_13_", mun$n3_13), tipo = "n3_13", nome = mun$n3_13_nome)),
    unique(data.frame(id = paste0("n2_13_", mun$n2_13), tipo = "n2_13", nome = mun$n2_13_nome)),
    unique(data.frame(id = paste0("n3_24_", mun$n3_24), tipo = "n3_24", nome = mun$n3_24_nome)),
    unique(data.frame(id = paste0("n2_24_", mun$n2_24), tipo = "n2_24", nome = mun$n2_24_nome)),
    data.frame(id = names(rp_nomes), tipo = "rp", nome = unname(rp_nomes)),
    data.frame(id = names(ars_nomes), tipo = "ars", nome = unname(ars_nomes)),
    data.frame(id = c("pt1", "pt"), tipo = c("cont", "pais"), nome = c("Continente", "Portugal"))
  )
  uni <- atribuir_ids(uni, file.path(raiz, "inst", "geo", "uni.csv"))
  stopifnot(!anyDuplicated(uni$id), !anyNA(uni$id))
  id_de <- function(nomes, tipos) uni$id[match(paste(tipos, nomes), paste(uni$tipo, uni$nome))]
  id_uls <- setNames(uni$id[uni$tipo %in% c("uls", "ulsp")], uni$nome[uni$tipo %in% c("uls", "ulsp")])

  # ------------------------------------------------------------ pertenças
  pert <- rbind(
    data.frame(uni = paste0("m", mun$dico), dico = mun$dico),
    data.frame(uni = id_uls[inteiros$uls], dico = inteiros$dico),
    do.call(rbind, lapply(grupos, function(g) {
      data.frame(uni = id_de(nome_grupo(g), "ulsg"), dico = unique(inteiros$dico[inteiros$uls %in% g]))
    })),
    data.frame(uni = paste0("n3_13_", mun$n3_13), dico = mun$dico),
    data.frame(uni = paste0("n2_13_", mun$n2_13), dico = mun$dico),
    data.frame(uni = paste0("n3_24_", mun$n3_24), dico = mun$dico),
    data.frame(uni = paste0("n2_24_", mun$n2_24), dico = mun$dico),
    data.frame(uni = mun$rp, dico = mun$dico)[!is.na(mun$rp), ],
    data.frame(uni = mun$ars, dico = mun$dico)[!is.na(mun$ars), ],
    data.frame(uni = "pt1", dico = mun$dico[mun$n1 == "pt1"]),
    data.frame(uni = "pt", dico = mun$dico)
  )
  pert <- unique(pert)
  rownames(pert) <- NULL
  stopifnot(!anyNA(pert$dico), all(pert$uni %in% uni$id))

  freg <- data.frame(cod = freg$dtmnfr, freguesia = freg$freguesia, dico = freg$dico,
                     uni = unname(id_uls[freg$uls]), inteiro = freg$inteiro)
  freg <- freg[order(freg$dico, freg$uni, freg$cod), ]
  stopifnot(!anyNA(freg$uni))

  # A ordem das linhas é a dos ficheiros anteriores (a ordem geográfica do INE,
  # que as listas da aplicação seguem); as linhas novas vão para o fim.
  pasta <- file.path(raiz, "inst", "geo")
  mun <- manter_ordem(mun, file.path(pasta, "mun.csv"), "dico")
  uni <- manter_ordem(uni, file.path(pasta, "uni.csv"), "id")
  pert <- manter_ordem(pert, file.path(pasta, "pert.csv"), c("uni", "dico"))
  escrever_csv(mun, "inst", "geo", "mun.csv", raiz = raiz)
  escrever_csv(uni, "inst", "geo", "uni.csv", raiz = raiz)
  escrever_csv(pert, "inst", "geo", "pert.csv", raiz = raiz)
  escrever_csv(freg, "inst", "geo", "freg.csv", raiz = raiz)
  message(sprintf("geografia: %d municípios, %d unidades, %d pertenças, %d freguesias repartidas",
                  nrow(mun), nrow(uni), nrow(pert), nrow(freg)))
  invisible(list(mun = mun, uni = uni, pert = pert, freg = freg))
}

manter_ordem <- function(x, anterior, chave) {
  if (!file.exists(anterior)) return(x)
  antes <- utils::read.csv(anterior, encoding = "UTF-8", colClasses = "character")
  if (!all(chave %in% names(antes))) return(x)
  k <- function(d) do.call(paste, c(unname(as.list(d[chave])), sep = "\r"))
  o <- order(match(k(x), k(antes)), seq_len(nrow(x)), na.last = TRUE)
  out <- x[o, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Ids permanentes: os do ficheiro anterior, por tipo e nome; os novos recebem o
# número seguinte do seu prefixo (u, ug). Os ids de municípios, NUTS, regiões e
# país já vêm feitos (saem de códigos).
atribuir_ids <- function(uni, anterior) {
  antes <- if (file.exists(anterior)) utils::read.csv(anterior, encoding = "UTF-8", colClasses = "character") else NULL
  if (!is.null(antes)) {
    falta <- is.na(uni$id)
    uni$id[falta] <- antes$id[match(paste(uni$tipo[falta], uni$nome[falta]),
                                    paste(antes$tipo, antes$nome))]
    # Uma ULS pode passar de inteira a partilhada (ou o contrário) sem mudar de id.
    falta <- is.na(uni$id) & uni$tipo %in% c("uls", "ulsp")
    uni$id[falta] <- antes$id[match(uni$nome[falta], antes$nome[antes$tipo %in% c("uls", "ulsp")])]
  }
  for (pref in c(u = "uls|ulsp", ug = "ulsg")) {
    falta <- which(is.na(uni$id) & grepl(paste0("^(", pref, ")$"), uni$tipo))
    if (length(falta) == 0) next
    p <- names(which(c(u = "uls|ulsp", ug = "ulsg") == pref))
    usados <- suppressWarnings(as.integer(sub(paste0("^", p), "", uni$id[grepl(paste0("^", p, "[0-9]+$"), uni$id)])))
    prox <- max(c(0L, usados), na.rm = TRUE)
    novos <- prox + seq_along(falta)
    uni$id[falta] <- if (p == "u") sprintf("u%02d", novos) else paste0("ug", novos)
    if (!is.null(antes)) message("  ids novos: ", paste(uni$id[falta], uni$nome[falta], collapse = "; "))
  }
  uni
}

# As fronteiras para os mapas, do geopt (CAOP simplificada, ilhas em caixas
# junto ao continente). Uma tabela de coordenadas por nível (id, parte, anel,
# x, y), com os ids do pels: a aplicação desenha-as com o ggplot2 e não precisa
# do sf nem do geopt.
construir_mapas <- function(raiz = ".") {
  suppressMessages(library(sf))
  uni <- utils::read.csv(file.path(raiz, "inst", "geo", "uni.csv"), encoding = "UTF-8", colClasses = "character")

  # Uma parte por polígono e um anel por contorno (o primeiro é o exterior, os
  # outros buracos), como o geom_polygon espera em group/subgroup.
  poligonos <- function(mapa, ids) {
    ok <- !is.na(ids)
    mapa <- mapa[ok, ]
    ids <- ids[ok]
    out <- lapply(seq_len(nrow(mapa)), function(i) {
      xy <- sf::st_coordinates(sf::st_cast(sf::st_geometry(mapa)[i], "MULTIPOLYGON"))
      parte <- paste(i, xy[, "L2"], sep = ".")
      data.frame(id = ids[[i]], parte = parte, anel = paste(parte, xy[, "L1"], sep = "."),
                 x = round(xy[, "X"], 5), y = round(xy[, "Y"], 5))
    })
    do.call(rbind, out)
  }
  escrever <- function(mapa, ids, n, esperado) {
    fr <- mapa$geopt_type == "boundary"
    x <- poligonos(mapa[fr, ], ids[fr])
    falta <- setdiff(esperado, x$id)
    if (length(falta)) stop("mapa ", n, ": sem fronteira para ", paste(falta, collapse = ", "), call. = FALSE)
    nanoparquet::write_parquet(x, file.path(raiz, "inst", "geo", paste0("mapa_", n, ".parquet")))
    message("mapa ", n, ": ", length(unique(x$id)), " unidades, ", nrow(x), " pontos")
  }
  ids_tipo <- function(t) uni$id[uni$tipo %in% t]

  m <- get_map("municipio")
  escrever(m, paste0("m", m$dtmn), "mun", ids_tipo("mun"))
  for (v in c("2013", "2024")) {
    s <- substr(v, 3, 4)
    for (k in c("3", "2")) {
      mp <- get_map(paste0("nuts", k), nuts_vintage = v)
      n <- paste0("n", k, "_", s)
      escrever(mp, paste0(n, "_", sub("^PT", "", mp[[paste0("nuts", k, "_cod")]])), n, ids_tipo(n))
    }
  }
  u <- get_map("uls")
  nome <- ifelse(u$uls %in% names(NOMES_ULS), NOMES_ULS[u$uls], u$uls)
  id_uls <- setNames(uni$id[uni$tipo %in% c("uls", "ulsp")], uni$nome[uni$tipo %in% c("uls", "ulsp")])
  escrever(u, unname(id_uls[nome]), "uls", unname(id_uls))

  # Caixas das ilhas.
  cx <- m[m$geopt_type == "frame", ]
  xy <- sf::st_coordinates(sf::st_cast(sf::st_geometry(cx), "MULTILINESTRING"))
  nanoparquet::write_parquet(data.frame(caixa = paste(xy[, "L2"], xy[, "L1"], sep = "."), x = xy[, "X"], y = xy[, "Y"]),
                             file.path(raiz, "inst", "geo", "mapa_caixas.parquet"))
  invisible(NULL)
}

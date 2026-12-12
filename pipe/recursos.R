# Recursos de saúde e ambiente, do INE. Escreve inst/dados/recursos.parquet:
#   ano, geo, medida, valor
# com as medidas
#   farmacias   farmácias e postos farmacêuticos móveis (localização)
#   camas       camas dos hospitais, lotação praticada (localização do hospital)
#   agua_x      água segura (%) vezes a população residente a 31/12
#   agua_pop    população residente a 31/12 dos municípios com água segura
# A água segura é uma percentagem sem denominador publicado: nas unidades com
# mais de um município, a média ponderada pela população (agua_x / agua_pop);
# em Portugal e no Continente, o valor publicado pelo INE (agua_x leva a
# população do conjunto, para que a razão o devolva).
# geo é o DICO, "pt" ou "pt1". Nos anos com duas edições, a mais recente.

source(file.path("pipe", "ine.R"))

RECURSOS <- list(
  farmacias = list("0000370" = 2002:2010, "0008208" = 2011:2021, "0013201" = 2022:2100),
  camas = list("0000070" = 2002:2012, "0008100" = 2013:2021, "0012859" = 2022:2100),
  agua = list("0007253" = 2004:2013, "0008663" = 2014:2021, "0014041" = 2022:2100)
)

construir_recursos <- function(raiz = ".", renovar_desde = Inf) {
  mun <- utils::read.csv(file.path(raiz, "inst", "geo", "mun.csv"), encoding = "UTF-8", colClasses = "character")
  dicos <- mun$dico
  rot <- c(dicos, "pt", "pt1")
  # População residente a 31/12, por município, e Portugal e Continente.
  pop <- as.data.frame(nanoparquet::read_parquet(file.path(raiz, "inst", "dados", "pop.parquet")))
  pop <- stats::aggregate(pop ~ ano + geo, data = pop[pop$geo %in% dicos, ], FUN = sum)
  cont <- pop$geo %in% dicos[as.integer(substr(dicos, 1, 2)) <= 18L]
  pop <- rbind(pop, stats::aggregate(pop ~ ano, data = pop, FUN = sum) |> transform(geo = "pt"),
               stats::aggregate(pop ~ ano, data = pop[cont, ], FUN = sum) |> transform(geo = "pt1"))
  out <- list()
  for (med in names(RECURSOS)) {
    ed <- RECURSOS[[med]]
    n <- 0L
    for (i in names(ed)) {
      for (a in intersect(ed[[i]], ine_anos(i))) {
        r <- medida_ano(i, a, renovar = a >= renovar_desde)
        r$geo <- geo_ine(r$geocod, dicos)
        r <- r[r$geo %in% rot & !is.na(r$valor), ]
        if (nrow(r) == 0) next
        n <- n + 1L
        if (med == "agua") {
          p <- pop$pop[match(paste(a, r$geo), paste(pop$ano, pop$geo))]
          r <- r[!is.na(p), ]; p <- p[!is.na(p)]
          out[[length(out) + 1]] <- data.frame(ano = as.integer(a), geo = r$geo, medida = c(rep("agua_x", nrow(r)), rep("agua_pop", nrow(r))),
                                               valor = c(r$valor * p, p))
        } else {
          out[[length(out) + 1]] <- data.frame(ano = as.integer(a), geo = r$geo, medida = med, valor = as.numeric(r$valor))
        }
      }
    }
    message(med, ": ", n, " anos")
  }
  x <- do.call(rbind, out)
  x <- x[order(x$medida, x$ano, x$geo), ]
  rownames(x) <- NULL
  # Verificações: percentagens entre 0 e 100; contagens não negativas.
  w <- x[x$medida == "agua_x", ]
  pw <- x$valor[x$medida == "agua_pop"]
  stopifnot(all(w$valor / pw >= 0 & w$valor / pw <= 100), all(x$valor[x$medida %in% c("farmacias", "camas")] >= 0))
  ult <- max(x$ano[x$geo == "pt"])
  message("Portugal ", ult, ": ", paste(x$medida[x$geo == "pt" & x$ano == ult], round(x$valor[x$geo == "pt" & x$ano == ult]), collapse = ", "))
  escrever_pq(x, "recursos", raiz)
  invisible(x)
}

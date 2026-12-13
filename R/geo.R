# Unidades geográficas e pertenças.
#
# Tudo se calcula ao nível do município (DICO). Uma unidade é uma lista de
# municípios com pesos: 1 no modo "inteiro"; nas seis ULS que partilham
# municípios, no modo "freguesias", a parte das suas freguesias, que depende da
# base de ponderação (grupo etário, mulheres 15-49, nados-vivos ou óbitos do
# ano...).

MODOS_PARTILHA <- c("Município inteiro" = "inteiro", "Ponderação por freguesias" = "freguesias")

TIPOS_UNIDADE <- c(
  mun = "Município", uls = "ULS", ulsp = "ULS (partilha município)", ulsg = "Grupo de ULS",
  n3_13 = "NUTS III (2013)", n2_13 = "NUTS II (2013)", n3_24 = "NUTS III (2024)", n2_24 = "NUTS II (2024)",
  rp = "Região administrativa", ars = "Região de saúde (antiga ARS)", cont = "Continente", pais = "Portugal"
)

geo_mun <- function() em_cache("geo:mun", function() ler_csv_inst("geo", "mun.csv"))
# As regiões-plano (CCDR) mostram-se como regiões administrativas, com o tipo
# no nome para não se confundirem com as NUTS II do mesmo nome.
geo_uni <- function() em_cache("geo:uni", function() {
  u <- ler_csv_inst("geo", "uni.csv")
  rp <- u$tipo == "rp"
  u$nome[rp] <- paste0("Região administrativa: ", u$nome[rp])
  u
})
geo_pert <- function() em_cache("geo:pert", function() ler_csv_inst("geo", "pert.csv"))

nome_uni <- function(id) {
  u <- geo_uni()
  out <- u$nome[match(id, u$id)]
  ifelse(is.na(out), id, out)
}

tipo_uni <- function(id) geo_uni()$tipo[match(id, geo_uni()$id)]

# As ULS com freguesias noutra ULS: só nelas o modo de partilha muda alguma coisa.
uni_partilhadas <- function() unique(dados("pesos")$uni)

# O modo de partilha. No modo "inteiro", o utilizador pode tirar municípios a
# uma ULS partilhada (a ULS Lisboa Ocidental sem Lisboa, por exemplo); as
# exclusões viajam no próprio modo, que chega a todos os cálculos e às chaves
# das caches: "inteiro;u32=1106;u21=1106+1107".
ler_modo <- function(modo) {
  p <- strsplit(modo %||% "inteiro", ";", fixed = TRUE)[[1]]
  excluir <- list()
  for (x in p[-1]) {
    kv <- strsplit(x, "=", fixed = TRUE)[[1]]
    excluir[[kv[1]]] <- strsplit(kv[2], "+", fixed = TRUE)[[1]]
  }
  list(base = p[1], excluir = excluir)
}

escrever_modo <- function(base, excluir = list()) {
  excluir <- excluir[lengths(excluir) > 0]
  if (base != "inteiro" || length(excluir) == 0) return(base)
  excluir <- excluir[order(names(excluir))]
  paste(c(base, paste0(names(excluir), "=", vapply(excluir, function(d) paste(sort(d), collapse = "+"), ""))), collapse = ";")
}

# O modo "inteiro" com as mesmas exclusões (para saber que municípios a unidade tem).
modo_inteiro <- function(modo) escrever_modo("inteiro", ler_modo(modo)$excluir)

# O modo por extenso, para notas e exportações.
rotulo_modo <- function(modo) {
  m <- ler_modo(modo)
  r <- names(MODOS_PARTILHA)[match(m$base, MODOS_PARTILHA)]
  if (length(m$excluir) == 0) return(r)
  sem <- vapply(names(m$excluir), function(u) {
    paste0(nome_uni(u), " sem ", paste(geo_mun()$nome[match(m$excluir[[u]], geo_mun()$dico)], collapse = ", "))
  }, "")
  paste0(r, " (", paste(sem, collapse = "; "), ")")
}

# Matriz unidades x municípios dos pesos, para uma base e um ano.
pesos_matriz <- function(unis, base = "total", ano = NA_integer_, modo = "inteiro") {
  # Sem ponderação por freguesias, os pesos não dependem da base nem do ano.
  md <- ler_modo(modo)
  if (md$base == "inteiro" || !any(unis %in% uni_partilhadas())) {
    return(em_cache(paste0("pm:", modo_inteiro(modo), ":", paste(unis, collapse = ",")),
                    function() pesos_inteiros(unis, md)))
  }
  m <- pesos_inteiros(unis, list(base = "inteiro", excluir = list()))
  w <- pesos_freguesia(base, ano)
  w <- w[w$uni %in% unis, , drop = FALSE]
  m[cbind(match(w$uni, unis), match(w$dico, geo_mun()$dico))] <- w$peso
  m
}

pesos_inteiros <- function(unis, md) {
  mun <- geo_mun()$dico
  p <- geo_pert()
  p <- p[p$uni %in% unis, , drop = FALSE]
  m <- matrix(0, length(unis), length(mun), dimnames = list(unis, mun))
  m[cbind(match(p$uni, unis), match(p$dico, mun))] <- 1
  for (u in intersect(names(md$excluir), unis)) m[u, intersect(md$excluir[[u]], mun)] <- 0
  m
}

# Pesos de freguesia de uma base. As bases "nasc" e "obit" são as partes reais
# do ano (registos por freguesia, desde 2014); antes disso, ou sem registo,
# valem as partes do censo de 2021 da base de recurso.
BASE_RECURSO <- c(nasc = "female_15_49", obit = "mortality")

pesos_freguesia <- function(base, ano = NA_integer_) {
  p <- dados("pesos")
  if (base %in% names(BASE_RECURSO)) {
    reais <- p[p$base == base & !is.na(p$ano) & p$ano == ano, , drop = FALSE]
    if (nrow(reais) > 0) return(reais)
    base <- BASE_RECURSO[[base]]
  }
  out <- p[p$base == base & is.na(p$ano), , drop = FALSE]
  if (nrow(out) == 0) out <- p[p$base == "total" & is.na(p$ano), , drop = FALSE]
  out
}

# Unidades oferecidas como local principal, agrupadas para um selectInput.
escolhas_unidades <- function(tipos, versao_nuts = "24") {
  u <- geo_uni()
  tipos <- sub("_vv$", paste0("_", versao_nuts), tipos)
  out <- lapply(tipos, function(t) {
    x <- u[u$tipo == t, , drop = FALSE]
    x <- x[order(x$nome), , drop = FALSE]
    stats::setNames(as.list(x$id), x$nome)
  })
  stats::setNames(out, unname(TIPOS_UNIDADE[tipos]))
}

# Os comparadores sugeridos para uma unidade: a NUTS II que a contém (versão
# escolhida) e o país.
comparadores_padrao <- function(uni, versao_nuts = "24") {
  p <- geo_pert()
  mun <- p$dico[p$uni == uni]
  m <- geo_mun()
  n2 <- unique(m[[paste0("n2_", versao_nuts)]][m$dico %in% mun])
  regional <- if (length(n2) == 1) paste0("n2_", versao_nuts, "_", n2) else character(0)
  setdiff(c(regional, "pt"), uni)
}

# A nota sobre as ULS que partilham municípios (redação proposta pela equipa
# do PNS, com as bases de ponderação que o pels usa).
texto_partilha <- function() {
  nomes <- sort(nome_uni(uni_partilhadas()))
  lista <- paste0(paste(nomes[-length(nomes)], collapse = ", "), " e ", nomes[length(nomes)])
  paste0("A unidade de observação, para fins estatísticos, é o município. Para as ULS que incluem freguesias de municípios ",
         "partilhados (", lista, "), o indicador calcula-se, como aproximação, com os municípios na sua totalidade ",
         "(\u00abMunicípio inteiro\u00bb, escolhendo quais entram) ou com a \u00abPonderação por freguesias\u00bb ",
         "(população dos Censos 2021; nados-vivos e óbitos por freguesia de cada ano desde 2014).")
}

# A região administrativa que contém a unidade (todos os seus municípios), ou
# nenhuma (o Continente, Portugal, as regiões autónomas).
regiao_admin <- function(u) {
  p <- geo_pert()
  mem <- p$dico[p$uni == u]
  if (length(mem) == 0) return(character(0))
  rps <- geo_uni()$id[geo_uni()$tipo == "rp"]
  dentro <- rps[vapply(rps, function(r) all(mem %in% p$dico[p$uni == r]), logical(1))]
  setdiff(dentro, u)[1][!is.na(setdiff(dentro, u)[1])]
}

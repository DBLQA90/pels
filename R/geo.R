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
  rp = "Região-plano", ars = "Região de saúde (antiga ARS)", cont = "Continente", pais = "Portugal"
)

geo_mun <- function() em_cache("geo:mun", function() ler_csv_inst("geo", "mun.csv"))
geo_uni <- function() em_cache("geo:uni", function() ler_csv_inst("geo", "uni.csv"))
geo_pert <- function() em_cache("geo:pert", function() ler_csv_inst("geo", "pert.csv"))

nome_uni <- function(id) {
  u <- geo_uni()
  out <- u$nome[match(id, u$id)]
  ifelse(is.na(out), id, out)
}

tipo_uni <- function(id) geo_uni()$tipo[match(id, geo_uni()$id)]

# As ULS com freguesias noutra ULS: só nelas o modo de partilha muda alguma coisa.
uni_partilhadas <- function() unique(dados("pesos")$uni)

# Matriz unidades x municípios dos pesos, para uma base e um ano.
pesos_matriz <- function(unis, base = "total", ano = NA_integer_, modo = "inteiro") {
  mun <- geo_mun()$dico
  p <- geo_pert()
  p <- p[p$uni %in% unis, , drop = FALSE]
  m <- matrix(0, length(unis), length(mun), dimnames = list(unis, mun))
  m[cbind(match(p$uni, unis), match(p$dico, mun))] <- 1
  if (!identical(modo, "freguesias") || !any(unis %in% uni_partilhadas())) return(m)
  w <- pesos_freguesia(base, ano)
  w <- w[w$uni %in% unis, , drop = FALSE]
  m[cbind(match(w$uni, unis), match(w$dico, mun))] <- w$peso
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

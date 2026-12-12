# Catálogo de indicadores (inst/cat/ind.csv): manda na navegação, nos modos
# disponíveis, na ficha técnica e nas notas das exportações.
#
#   estado  pronto  calculado no pels
#           migrar  existe na app actual, por trazer
#           falta   sem fonte ainda
#   adim    1 se não depende do tamanho da unidade (taxa, proporção, índice):
#           só esses levam comparadores e mapa
#   prev    método de previsão (nenhuma, mean6, inla)
#   plan    1 se tem modo planeamento

catalogo <- function() {
  em_cache("cat:ind", function() {
    x <- ler_csv_inst("cat", "ind.csv")
    x$ordem <- as.integer(x$ordem)
    x$casas <- as.integer(x$casas)
    x$janela <- as.integer(x$janela)
    x$adim <- x$adim == "1"
    x$plan <- x$plan == "1"
    x
  })
}

capitulos <- function() em_cache("cat:cap", function() ler_csv_inst("cat", "cap.csv"))

ind_info <- function(id) {
  x <- catalogo()
  r <- x[x$id == id, , drop = FALSE]
  if (nrow(r) != 1) stop("Indicador desconhecido: ", id, call. = FALSE)
  as.list(r)
}

ind_do_cap <- function(cap) {
  x <- catalogo()
  x <- x[x$cap == cap, , drop = FALSE]
  sec_ordem <- match(x$sec, unique(x$sec))
  x[order(sec_ordem, x$ordem), , drop = FALSE]
}

ESTADOS <- c(pronto = "Disponível", migrar = "Em migração da app actual", falta = "Sem fonte de dados por agora")

# Modos que um indicador admite.
modos_ind <- function(id) {
  i <- ind_info(id)
  c("obs", if (i$prev != "nenhuma") "prev", if (i$plan) "plan", if (i$adim) "mapa")
}

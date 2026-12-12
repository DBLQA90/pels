# Catálogo de indicadores (inst/cat/ind.csv): manda na navegação, nos modos
# disponíveis, na ficha técnica e nas notas das exportações.
#
#   estado  pronto  calculado no pels
#           migrar  existe na aplicação de mortalidade, por trazer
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
    x$sexos <- ifelse(is.na(x$sexos), "HM", x$sexos)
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

ESTADOS <- c(pronto = "Disponível", migrar = "Em migração da aplicação de mortalidade", falta = "Sem fonte de dados por agora")

# Modos que um indicador admite.
modos_ind <- function(id) {
  i <- ind_info(id)
  c("obs", if (i$prev != "nenhuma") "prev", if (i$plan) "plan", if (tem_mapa(id)) "mapa")
}

# Mapa: indicadores adimensionais com um valor por unidade (a pirâmide não).
tem_mapa <- function(id) {
  i <- ind_info(id)
  i$adim && i$graf != "piramide"
}

# Indicadores de janela plurianual (triénios): o ano guardado é o último; o
# rótulo mostra o período, "2022-2024".
rotulo_ano <- function(ano, janela = 1L) {
  janela <- if (is.na(janela)) 1L else as.integer(janela)
  if (janela <= 1L) return(as.character(ano))
  paste0(ano - janela + 1L, "-", ano)
}

SEXOS <- c(HM = "Ambos os sexos", H = "Homens", M = "Mulheres")

sexos_ind <- function(id) strsplit(ind_info(id)$sexos, ";", fixed = TRUE)[[1]]

# Quebras de série que um indicador atravessa no período: data.frame(ano, nota),
# com `ano` o primeiro ano da série nova. Um indicador de triénio atravessa-a
# enquanto o triénio a contém.
quebras <- function() em_cache("cat:quebras", function() {
  x <- ler_csv_inst("cat", "quebras.csv")
  x$ano <- as.integer(x$ano)
  x
})

quebras_ind <- function(id, anos) {
  i <- ind_info(id)
  if (is.na(i$dep) || !nzchar(i$dep)) return(quebras()[0, c("ano", "nota")])
  q <- quebras()
  q <- q[q$dep %in% strsplit(i$dep, ";", fixed = TRUE)[[1]], , drop = FALSE]
  q[q$ano > min(anos) & q$ano <= max(anos), c("ano", "nota"), drop = FALSE]
}

# Primeira letra em minúscula (sem mexer em siglas como INE).
minuscula <- function(x) paste0(tolower(substr(x, 1, 1)), substring(x, 2))

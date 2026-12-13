# Constrói o armazém do pels a partir das fontes (INE e geopt), por ordem.
#
#   Rscript pipe/tudo.R [renovar=AAAA] [raiz=.] [so=geo,pop,...]
#
# renovar=AAAA volta a pedir ao INE os anos a partir de AAAA (os provisórios,
# que o INE revê); os outros pedidos vêm da cache (PELS_BRUTOS, por omissão a
# pasta de cache do utilizador). A primeira construção, sem cache, demora umas
# duas horas: o INE responde devagar e limita o ritmo dos pedidos.
#
# Depois: Rscript pipe/comparar.R <armazém anterior> mostra o que mudou, e
# Rscript pipe/publicar.R põe o armazém numa versão (release) do GitHub.

args <- commandArgs(trailingOnly = TRUE)
arg <- function(n, padrao) {
  x <- sub(paste0("^", n, "="), "", grep(paste0("^", n, "="), args, value = TRUE))
  if (length(x)) x[[1]] else padrao
}
raiz <- normalizePath(arg("raiz", "."), mustWork = TRUE)
renovar <- as.numeric(arg("renovar", "Inf"))
so <- strsplit(arg("so", "geo,mapas,pop,pop_r2020,nasc,peri,censo,obit,obit_causa,pesos,csp,recursos,contexto,iefp,periodos"), ",")[[1]]
# O 31/12/2020 revisto deduz-se da população de 2021: refaz-se sempre com ela.
if ("pop" %in% so) so <- union(so, "pop_r2020")
dir.create(file.path(raiz, "inst", "dados"), showWarnings = FALSE, recursive = TRUE)

for (f in c("ine", "geo", "dem", "peri", "obit", "pesos", "sns", "recursos", "contexto", "iefp", "periodos")) source(file.path("pipe", paste0(f, ".R")))
passo <- function(n, f) {
  if (!n %in% so) return(invisible())
  t0 <- Sys.time()
  message("== ", n)
  f()
  message("   ", format(round(Sys.time() - t0)))
}
passo("geo", function() construir_geo(raiz))
passo("mapas", function() construir_mapas(raiz))
passo("pop", function() construir_pop(raiz, renovar))
passo("pop_r2020", function() construir_pop_r2020(raiz, renovar))
passo("nasc", function() construir_nasc(raiz, renovar))
passo("peri", function() construir_peri(raiz, renovar))
passo("censo", function() construir_censo(raiz))
passo("obit", function() construir_obit(raiz, renovar))
passo("obit_causa", function() construir_obit_causa(raiz, renovar))
passo("pesos", function() construir_pesos(raiz))
passo("csp", function() construir_csp(raiz))
passo("recursos", function() construir_recursos(raiz, renovar))
passo("contexto", function() construir_contexto(raiz, renovar))
passo("iefp", function() construir_iefp(raiz, renovar))
passo("periodos", function() construir_periodos(raiz))
writeLines(format(Sys.time(), "%Y-%m-%d %H:%M"), file.path(raiz, "inst", "dados", "construido.txt"))

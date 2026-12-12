# Recursos de saúde e ambiente (INE): farmácias, camas hospitalares e água
# segura. Contagens por localização, somadas como as outras (nas ULS que
# partilham municípios, ponderadas pela população das freguesias); a água
# segura é uma percentagem, ponderada pela população residente.

IND_RECURSOS <- c("farmacias", "camas", "agua_segura")

componente_recurso <- function(medida, unis, anos, modo = "inteiro") {
  x <- agregar("recursos", unis, anos, modo, "total", function(d) d$medida == medida, valor = "valor")
  matriz_uni_ano(x, unis, anos)
}

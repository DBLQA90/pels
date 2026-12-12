# pels: Perfil Local de Saúde dinâmico

Indicadores demográficos, socioeconómicos e de saúde para municípios, ULS e regiões de Portugal,
organizados como os Perfis Locais de Saúde (Quem somos? · Como vivemos? · Que escolhas fazemos? ·
Que saúde temos?), numa aplicação Shiny. Vai substituir, por fases, a
[aplicação de mortalidade](https://github.com/DBLQA90/mortality-shiny-app).

**Estado (Dezembro de 2026):** fase 3 de 6. O capítulo "Quem somos?" está calculado e verificado contra a
aplicação actual, incluindo a esperança de vida (por sexo); há mapas para os indicadores adimensionais e o perfil
em PDF. Os restantes capítulos mostram a estrutura e o estado de cada indicador. Previsão e planeamento entram com
o capítulo da mortalidade. Ver
[docs/desenho.md](docs/desenho.md) e [docs/inventario.csv](docs/inventario.csv).

## Abrir

Descarregue o ZIP (botão "Code" → "Download ZIP"), extraia-o e, no R, dentro da pasta `pels-main`:

```r
install.packages(c("pkgload", "shiny", "bslib", "ggplot2", "ggiraph", "reactable",
                   "nanoparquet", "openxlsx2", "ragg", "svglite", "systemfonts"))
shiny::runApp()
```

O perfil em PDF precisa do [Quarto](https://quarto.org), que já vem com o RStudio e o Positron: a aplicação
procura-o aí, no `PATH` ou em `QUARTO_PATH`. Não precisa de LaTeX (usa o Typst, que vem com o Quarto).

## Organização

| Pasta | O quê |
|---|---|
| `R/` | o pacote: `geo` unidades e pertenças, `agr` agregação, `ind` indicadores, `fig` gráficos, `mapa` mapas, `ev` esperança de vida, `exp` exportações, `pdf` perfil em PDF, `mod_*` módulos Shiny, `app` a aplicação |
| `inst/cat/` | catálogo de indicadores (`ind.csv`), capítulos, ligações, quebras de série |
| `inst/geo/` | municípios (DICO), unidades, pertenças, fronteiras para os mapas (CAOP) |
| `inst/dados/` | armazém (parquet); `PELS_DADOS` aponta para outra pasta |
| `pipe/` | construção do armazém; por agora `ponte*.R` lêem os dados da aplicação actual |
| `tests/` | regressão contra a aplicação actual, geografia, figuras, caminhos |

Regras: os nomes de ficheiro saem de códigos curtos (nunca de nomes de causas ou unidades) e nenhum caminho passa
de 100 caracteres dentro do ZIP; os testes falham se isso acontecer. Folhas de cálculo não entram no repositório.

## Testes

```r
pkgload::load_all(); testthat::test_dir("tests/testthat")
```

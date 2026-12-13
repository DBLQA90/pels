# pels: Perfil Local de Saúde dinâmico

Indicadores demográficos, socioeconómicos e de saúde para municípios, ULS e regiões de Portugal,
organizados como os Perfis Locais de Saúde (Quem somos? · Como vivemos? · Que escolhas fazemos? ·
Que saúde temos?), numa aplicação Shiny. Vai substituir, por fases, a
[aplicação de mortalidade](https://github.com/DBLQA90/mortality-shiny-app).

**Estado (dezembro de 2026):** fase 3 de 6. O capítulo "Quem somos?" está calculado, incluindo a esperança de vida
(por sexo), e validado contra os valores que o INE publica por município; há mapas para os indicadores
adimensionais e o perfil em PDF. Os dados vêm diretamente do INE e do geopt, por um pipeline próprio. Os restantes
capítulos mostram a estrutura e o estado de cada indicador. Previsão e planeamento entram com o capítulo da
mortalidade. Ver [docs/desenho.md](docs/desenho.md) e [docs/inventario.csv](docs/inventario.csv).

## Abrir

Descarregue o ZIP (botão "Code" → "Download ZIP"), extraia-o e, no R, dentro da pasta `pels-main`:

```r
install.packages(c("pkgload", "shiny", "bslib", "ggplot2", "ggiraph", "reactable",
                   "nanoparquet", "openxlsx2", "ragg", "svglite", "systemfonts"))
shiny::runApp()
```

Os dados não vêm no ZIP: na primeira utilização, a aplicação descarrega a versão indicada em `inst/dados.dcf`
(um anexo das [versões](https://github.com/DBLQA90/pels/releases) do repositório, cerca de 2,5 MB) e guarda-a na
pasta de dados do utilizador. Enquanto o repositório for privado, a descarga precisa de um token do GitHub em
`GITHUB_PAT` (por exemplo `Sys.setenv(GITHUB_PAT = gitcreds::gitcreds_get()$password)`, ou com `usethis`).
`PELS_DADOS` aponta para outra pasta com o armazém.

O perfil em PDF precisa do [Quarto](https://quarto.org), que já vem com o RStudio e o Positron: a aplicação
procura-o aí, no `PATH` ou em `QUARTO_PATH`. Não precisa de LaTeX (usa o Typst, que vem com o Quarto).

## Organização

| Pasta | O quê |
|---|---|
| `R/` | o pacote: `dat` leitura e descarga do armazém, `geo` unidades e pertenças, `agr` agregação, `ind` indicadores, `fig` gráficos, `mapa` mapas, `ev` esperança de vida, `exp` exportações, `pdf` perfil em PDF, `mod_*` módulos Shiny, `app` a aplicação |
| `inst/cat/` | catálogo de indicadores (`ind.csv`), capítulos, ligações, quebras de série |
| `inst/geo/` | municípios (DICO), unidades, pertenças, freguesias repartidas, fronteiras para os mapas (CAOP) |
| `inst/dados/` | armazém (parquet), fora do git; `inst/dados.dcf` diz que versão publicada usar |
| `pipe/` | pipeline: `ine` cliente do INE, `geo` geografia (geopt), `dem` população, nados-vivos e Censos, `obit` óbitos, `pesos` ponderação por freguesias, `tudo` corre tudo, `comparar`, `refs`, `publicar` |
| `tests/` | validação contra o INE, regressão, geografia, figuras, PDF, caminhos |

Regras: os nomes de ficheiro saem de códigos curtos (nunca de nomes de causas ou unidades) e nenhum caminho passa
de 100 caracteres dentro do ZIP; os testes falham se isso acontecer. Folhas de cálculo não entram no repositório.
O texto segue o Acordo Ortográfico de 1990.

## Atualizar os dados

```sh
Rscript pipe/tudo.R renovar=2024          # pede de novo ao INE os anos desde 2024; o resto vem da cache
Rscript pipe/comparar.R <armazém anterior> # o que mudou, tabela a tabela
Rscript pipe/refs.R                       # valores publicados pelo INE para a validação
Rscript pipe/instantaneo.R                # só se a mudança for deliberada: refaz os instantâneos de regressão
Rscript pipe/publicar.R                   # nova versão no GitHub e inst/dados.dcf (fazer commit)
```

O pipeline precisa, além do que a aplicação usa, de `curl`, `jsonlite`, `geopt` e `sf`; fala diretamente com a API
JSON do INE, um período por pedido quando a série excede o limite de linhas. Os pedidos ao INE ficam em cache
(`PELS_BRUTOS`, por omissão a pasta de cache do utilizador): a primeira construção demora umas duas horas, porque
o INE responde devagar e limita o ritmo dos pedidos; as seguintes, minutos. Os óbitos por causa (`so=obit_causa`,
65 causas × ano × município) são a parte mais lenta: sem cache, umas sete horas. Nunca fazer pedidos ao INE em
paralelo: o INE responde com 429 e depois bloqueia durante horas.

Passos (`so=` escolhe alguns, separados por vírgulas):

| Passo | Fonte | Ficheiros |
|---|---|---|
| `geo`, `mapas` | geopt, INE | `inst/geo/*.csv`, mapas |
| `pop`, `pop_r2020` | INE | população residente; 31/12/2020 na base revista |
| `nasc`, `peri` | INE | nados-vivos; gestação, peso ao nascer, óbitos infantis e perinatais |
| `censo`, `pesos` | INE | Censos; pesos das freguesias nas ULS que partilham municípios |
| `obit`, `obit_causa` | INE | óbitos por idade e sexo; por causa (lista sucinta europeia) |
| `csp` | SNS, Portal da Transparência | cuidados de saúde primários por ULS, desde 2024 |
| `recursos` | INE | farmácias, camas hospitalares, água segura |
| `contexto` | INE | RSI, pensões, resíduos, poder de compra, emprego e ganho (Quadros de Pessoal), escolaridade (Censos) |
| `iefp` | IEFP | desemprego registado por município do Continente (folhas mensais desde 2013, média anual) |
| `periodos` | — | período com valores de cada indicador (para a ficha técnica), calculado do armazém já construído |

## Testes

```r
pkgload::load_all(); testthat::test_dir("tests/testthat")
```

`test-ine.R` compara, município a município, os indicadores calculados com os que o INE publica já calculados
(índices de envelhecimento e de dependência, taxa bruta de natalidade, índice sintético de fecundidade), a menos
do arredondamento do INE.

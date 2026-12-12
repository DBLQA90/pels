# Perfil Local de Saúde dinâmico: desenho inicial

Rascunho de 2026-12-12. Serve para discutir antes de escrever código.

## 1. Referências

- **PeLS 2020** (ARS Norte, https://dspn-observatorio.github.io/2020/A06_Braga/). É um livro de Excel exportado para
  HTML, com gráficos em imagem. Dele tiramos a estrutura editorial: as quatro perguntas, o quadro resumo, a ficha
  técnica e as ligações. Compara ACES, ARS e Continente.
- **Indicadores de Apoio ao PLS v26** (PNS 2030, `Indicadores_Apoio_PLS_v26.xlsx`). É a versão atual e nacional
  do mesmo modelo, já organizada por ULS e município, com os indicadores I1–I65 arrumados pelas mesmas perguntas.
  O I57 (mortalidade padronizada por causa) remete para "ferramenta separada", que é a aplicação de mortalidade.
  **É a lista de base.** O PeLS 2020 acrescenta alguns indicadores que o v26 deixou cair (crime, abandono escolar,
  VIH, tuberculose).
- O inventário indicador a indicador está em `inventario.csv`. Resumo: **das 47 linhas, 33 já existem na app
  atual, 3 existem em parte e 11 faltam.** Dos que faltam:
  - 7 vêm do INE ou do IEFP e são fáceis de obter (desemprego IEFP, subsídios de desemprego, água, drenagem, água
    segura, crime, abandono escolar);
  - 2 vêm do INSA e da DGS (VIH, tuberculose);
  - 2 são os ICPC-2 dos CSP (I34, I49), que não têm fonte aberta.

## 2. Decisões do responsável (2026-12-12)

1. A estrutura geral é a dos perfis.
2. Há uma unidade principal, escolhida com a mesma lógica da aplicação de mortalidade. Nas ULS que partilham municípios, o
   utilizador escolhe entre o município inteiro e a ponderação por freguesias, quando se aplica.
3. Os comparadores são escolha do utilizador: vários, de nível local, regional ou nacional, ou nenhum.
4. Quando se aplica, o utilizador escolhe entre só o observado ou também a previsão, o planeamento e os mapas.
   - Mapas só para indicadores adimensionais (taxas, proporções, índices).
   - Previsão só na mortalidade por agora, mas a estrutura tem de permitir alargá-la a outros indicadores.
5. O repositório é novo. Os nomes têm de ser curtos desde o início, por causa do problema dos caminhos longos no
   Windows (f4f05f8).
6. Há um PDF semelhante ao PeLS. Tabelas e imagens (gráficos e mapas) podem ser descarregadas. O que é
   interativo no ecrã tem de sair bem quando descarregado, sem sobreposições.
7. O alojamento fica no GitHub a curto prazo e talvez no site da DGS a longo prazo.

## 3. Navegação

**Barra de cima** (estrutura do PeLS):

```
Início · Quem somos? · Como vivemos? · Que escolhas fazemos? · Que saúde temos? · Num relance · Ficha técnica · Ligações · Explorar
```

**Barra do lado esquerdo** (tudo o resto, partilhada por todas as páginas):

- **Local:** tipo e unidade principal. Nas ULS que partilham municípios, escolhe-se entre o município inteiro e a
  ponderação por freguesias.
- **Comparadores:** escolha livre, que pode ficar vazia, organizada em três grupos:
  - locais: municípios e ULS;
  - regionais: NUTS III, NUTS II, regiões-plano e regiões de saúde;
  - nacionais: Continente e Portugal.

  Um dos comparadores pode ser a referência da significância.
- **Indicadores:** os da página aberta, para mostrar ou esconder.
- **Período.** Não há um painel de modos (decisão de 12/12/2026): cada indicador mostra os separadores que admite
  (Gráfico, Tabela, Mapa nos adimensionais; Previsão e Planeamento quando a mortalidade os trouxer). O PDF tem a
  opção "Incluir mapas".
- **Metodologia:** versão NUTS, população padrão, nível de confiança, dados corrigidos ou originais.

Cada página é uma sequência de **blocos de indicador**. Cada bloco tem um gráfico, uma tabela, uma nota curta, a
fonte e os botões de descarga.

## 4. Unidades e comparadores

- **Tipos de unidade:** município, ULS, NUTS III, NUTS II, Continente e Portugal. A freguesia só entra como nível
  de mapa.
- **Base de cálculo:** o armazém guarda **componentes** (numeradores e denominadores por sexo e idade) ao nível mais
  fino, ou seja, município e, para as ULS partilhadas, freguesia ou ponderação. Qualquer unidade ou conjunto de
  comparadores é uma soma de componentes, que é o que a aplicação de mortalidade já faz. Assim qualquer escolha do utilizador é
  rápida, sem pré-calcular todas as combinações.
- **Áreas-padrão pré-calculadas:** todas as ULS, NUTS, o Continente e Portugal. Servem o quadro resumo (pior e
  melhor ULS do Continente), os mapas e o PDF em lote.
- **Comparadores:** uma lista livre, que pode estar vazia. Um deles pode ser marcado como **referência da
  significância**, com o sinal ▲ ▼ = do PeLS. Por omissão é a NUTS II da unidade; sem comparadores, não há sinais.
- **Ponderação por freguesias:** só nas ULS que partilham municípios. Os indicadores sem dado por freguesia usam a
  ponderação da população, como hoje, e a nota do bloco di-lo.

## 5. O catálogo manda

Uma entrada por indicador (`inst/cat/ind.csv`) com estes campos:

- `id`, que é curto e em ASCII;
- capítulo e secção;
- nome e definição;
- fórmula e componentes;
- unidade de medida e casas decimais;
- janela (ano ou triénio);
- fonte;
- polaridade (se mais é melhor ou pior);
- `adim` (adimensional sim ou não, que decide se há mapa e comparadores);
- `prev` (`nenhuma`, `mean6` ou `inla`);
- `plan`;
- método do intervalo de confiança;
- quebras de série.

A navegação, os modos visíveis, a ficha técnica, o quadro resumo, os destaques e as notas das exportações saem
todos daqui.

**Previsão genérica.** A interface recebe uma série de numeradores e denominadores e devolve pontos e intervalos.
Hoje só os indicadores de mortalidade têm `prev` diferente de `nenhuma`. Pôr outro indicador em previsão é mudar o
catálogo e validar com o retroteste.

## 6. Arquitetura

```
pels/                       ← o ZIP do GitHub abre como pels-main/
  DESCRIPTION  app.R
  R/   geo_*.R   unidades, pertenças, ponderações
       dat_*.R   leitura do armazém
       ind_*.R   cálculo de indicadores, IC, significância
       prv_*.R   previsão (mean6, INLA, retroteste)
       fig_*.R   gráficos e mapas (um só objeto para o ecrã e o ficheiro)
       tab_*.R   tabelas
       mod_*.R   módulos Shiny (barra de escolhas, bloco, página, resumo)
       exp_*.R   exportações (xlsx, csv, png/svg, pdf)
  inst/cat/   ind.csv  causas.csv  geo.csv  ligacoes.csv
  inst/pdf/   perfil.qmd + modelo Typst
  pipe/       obter (INE, SNS, IEFP) → validar → construir o armazém
  dados/      armazém publicado, em parquet, poucos ficheiros, partido por domínio (pop, nasc, obit, causa, social, csp)
  tests/
```

- **Três camadas separadas.**
  - O `pipe/` corre fora da app (systemd hoje, outro agendador amanhã).
  - O pacote calcula.
  - Os módulos só mostram.
  - A app nunca escreve na sua pasta (cache em `tempdir`), o que já a prepara para um servidor com vários
    utilizadores.
- **O que se aproveita da aplicação de mortalidade:**
  - métodos: padronização, esperança de vida, mortalidade infantil, tendência, suavização de Bayes empírica, INLA,
    mean6;
  - lookups NUTS, ULS e freguesias, fronteiras;
  - correções de fonte;
  - `tools/fetch_*`;
  - os testes.

  Entram por cópia revista, não por dependência da app antiga.
- **Dados brutos e arquivo** ficam no pipeline. O repositório da app só leva o armazém publicado. Se passar de
  ~50 MB, vai para um GitHub Release e a app descarrega-o na primeira utilização.

## 7. Regras de nomes

- Nomes de ficheiro só a partir de códigos curtos: ASCII, minúsculas, sem espaços nem acentos, no máximo 30
  caracteres. **Nunca** a partir do nome de uma causa, indicador ou unidade.
- Os nomes legíveis vivem no catálogo, não no caminho.
- Um teste falha se algum caminho do repositório passar de 100 caracteres.
- Corre CI também em Windows (`windows-latest`): descarrega o ZIP, extrai-o, instala e abre a app.

## 8. Exportação

- **Gráficos:** ggplot2 + ggiraph. O mesmo objeto é interativo no ecrã (tooltips, clique) e vai para
  PNG/SVG/PDF com `ggsave` a dimensões fixas. Assim o descarregado é o que se vê, e não uma conversão do plotly.
  - O texto é dimensionado para o tamanho de exportação: rótulos longos quebrados, legendas fora da área do
    gráfico.
  - Há testes de imagem (vdiffr) com os nomes mais longos (p. ex. "ULS Póvoa de Varzim/Vila do Conde") para
    apanhar sobreposições.
- **Mapas:** polígonos pré-construídos (sf só na construção, como hoje), com `geom_polygon_interactive`.
- **Tabelas:** reactable no ecrã. Descarga em xlsx (openxlsx2) com uma folha "Notas" (definição, fonte, data de
  extração, marcas ‡ ≈ p), ou em csv.
- **PDF:** Quarto + Typst, parametrizado pelas mesmas escolhas da barra de topo e pelas mesmas funções da app.
  Não precisa de LaTeX, o que conta no Windows.
  - Na app, há um botão "Imprimir perfil".
  - No pipeline, gera-se em lote para todas as ULS.

## 9. Alojamento

- **Curto prazo, GitHub:**
  - o repositório, com a app a correr localmente em R como hoje;
  - GitHub Pages com os perfis estáticos (PDF/HTML) de cada ULS, gerados em lote. É o mesmo formato do
    observatório da ARS Norte.
- **Longo prazo, servidor da DGS:** Shiny Server ou Posit Connect. Os caminhos vêm de configuração
  (`PELS_DADOS`), sem nada fixo à máquina.

## 10. Fases

1. **Desenho e inventário** (este documento): validar.
2. **Esqueleto:**
   - pacote e catálogo;
   - armazém do capítulo "Quem somos?", construído pela pipeline própria (pipe/tudo.R, direto da API do INE); no início vinha dos snapshots da aplicação de mortalidade;
   - CI Linux + Windows com o teste de caminhos.
3. **"Quem somos?" do princípio ao fim:**
   - barra de escolhas (unidade, freguesias, comparadores);
   - módulo bloco;
   - descargas;
   - secção do PDF.
4. **"Que saúde temos?"**, a mortalidade: é onde há mais a reaproveitar. Inclui os modos previsão e mapa.
5. **"Como vivemos?" e "Que escolhas fazemos?"**, com as fontes novas (IEFP, subsídios de desemprego, água). Depois
   o quadro resumo, os destaques e a ficha técnica.
6. **Paridade com a aplicação de mortalidade**, e a seguir a troca.

## 11. Respostas do responsável (2026-12-12)

1. **Planeamento:** o utilizador decide. Ficam disponíveis as metas com a trajetória prevista e a comparação
   entre ULS com funil.
2. **Comparador regional:** NUTS II e regiões-plano, as duas. As regiões de saúde (antigas ARS) ficam também
   disponíveis, como na aplicação de mortalidade.
3. **ICPC-2 nos CSP:** as secções ficam vazias enquanto não houver dados em linha. Talvez se ocultem em breve.
4. **Indicadores que só estão no PeLS 2020:** entram. O catálogo vai evoluir por iterações.
5. **"Explorar":** sim, por agora, com as ferramentas avançadas da aplicação de mortalidade. Mais tarde decide-se onde as pôr.
6. **Repositório:** `pels`, na conta pessoal do GitHub, por agora.

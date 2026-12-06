# ofertaDemandaDocente

Pacote R para estimar indicadores de acesso escolar e projetar matrículas por
UF, etapa de ensino e ano. O pacote combina dados de matrículas por faixa etária,
projeções populacionais e metas de indicadores para simular trajetórias futuras.

## Instalação

Instale o pacote a partir do repositório remoto com `remotes`:

```r
install.packages("remotes")
remotes::install_github("fujisima/ofertaDemandaDocente")
```

Durante o desenvolvimento local, também é possível instalar a partir da raiz do
projeto:

```r
install.packages("remotes")
remotes::install_local(".")
```

Depois de instalar, carregue o pacote:

```r
library(ofertaDemandaDocente)
```

## Dados incluídos no pacote

As funções `ler_matricula_faixaetaria()`,
`ler_matricula_faixaetaria_etapa()`,
`ler_matriculas_rede_municipio_2025()` e
`ler_projecao_populacional_ibge()` leem, por padrão, snapshots em Parquet
incluídos no pacote. Assim, depois da instalação, é possível carregar os dados
sem configurar conexão com o MotherDuck:

```r
matriculas <- ler_matricula_faixaetaria()
matriculas_etapa <- ler_matricula_faixaetaria_etapa()
matriculas_rede <- ler_matriculas_rede_municipio_2025()
populacao <- ler_projecao_populacional_ibge()
```

## Configuração do MotherDuck

O MotherDuck continua disponível como fonte opcional para consultar os dados
diretamente no banco. Para usá-lo, configure um token no arquivo `.Renviron`:

```r
MOTHERDUCK_TOKEN="seu-token"
```

Reinicie a sessão R após editar o `.Renviron`. Para testar se o token está
disponível:

```r
Sys.getenv("MOTHERDUCK_TOKEN")
```

## Uso rápido

### Indicadores simples

```r
taxa_liquida_matricula(
  matriculas_faixa_adequada = 850,
  populacao_faixa_adequada = 1000
)

percentual_matriculas_fora_faixa(
  matriculas_fora_faixa = 120,
  total_matriculas = 1000
)
```

### Projeção logística

```r
projecao_logistica_target(
  t0 = 2025,
  tf = 2036,
  lim = 100,
  obs0 = 78,
  target = 95,
  t = 2026:2036
)
```

### Leitura de dados

Leia os dados incluídos no pacote:

```r
matriculas <- ler_matricula_faixaetaria()
matriculas_etapa <- ler_matricula_faixaetaria_etapa()
populacao <- ler_projecao_populacional_ibge()
```

Para consultar diretamente o MotherDuck, use `fonte = "motherduck"`:

```r
matriculas <- ler_matricula_faixaetaria(fonte = "motherduck")
matriculas_etapa <- ler_matricula_faixaetaria_etapa(fonte = "motherduck")
populacao <- ler_projecao_populacional_ibge(fonte = "motherduck")
```

Em seguida, calcule os indicadores observados:

```r
indicadores_observados <- calcular_indicadores_matricula_observados(
  matriculas = matriculas_etapa,
  populacao = populacao,
  matriculas_faixaetaria = matriculas,
  anos = 2016:2025
)
```

Crie metas gerais por faixa etária:

```r
metas <- criar_metas_indicadores_gerais(
  taxa_bruta_matricula = c(
    "0 a 3 anos" = 70,
    "4 a 5 anos" = 99,
    "6 a 10 anos" = 99,
    "11 a 14 anos" = 99,
    "15 a 17 anos" = 99,
    "18 a 19 anos" = 40
  ),
  taxa_liquida_matricula = c(
    "0 a 3 anos" = 60,
    "4 a 5 anos" = 98,
    "6 a 10 anos" = 99,
    "11 a 14 anos" = 98,
    "15 a 17 anos" = 95
  ),
  ano_target = 2036
)
```

Projete os indicadores por faixa etária:

```r
indicadores_projetados <- projetar_indicadores_matricula(
  indicadores_observados = indicadores_observados,
  populacao = populacao,
  metas = metas,
  anos = 2026:2036,
  ano_base = 2025
)

head(indicadores_projetados)
```

Componha a tabela final de matrículas por etapa de ensino:

```r
matriculas_etapa_projetadas <- compor_matriculas_etapa_projetadas(
  indicadores_projetados
)

head(matriculas_etapa_projetadas)
```

Para consultar uma UF específica em formato wide:

```r
matriculas_etapa_projetadas |>
  dplyr::filter(NO_UF == "Acre") |>
  dplyr::select(ANO, ETAPA_ENSINO, TOTAL_MATRICULAS) |>
  tidyr::pivot_wider(
    names_from = ETAPA_ENSINO,
    values_from = TOTAL_MATRICULAS
  )
```

## Projecao municipal controlada

Os indicadores observados e a populacao municipal projetada sao distribuidos
como snapshots Parquet dentro do pacote. Assim, as projecoes municipais nao
dependem de credenciais ou de acesso ao MotherDuck em tempo de execucao. A
populacao municipal projetada mantem fixa, por idade simples, a participacao
observada em 2025 de cada municipio na respectiva UF. Assim, a soma dos
municipios reproduz a projecao estadual em cada ano e idade.

Leia os indicadores observados e a populacao municipal:

```r
indicadores_municipio_observados <-
  ler_indicadores_matricula_observados_municipio()
populacao_municipio_projetada <-
  ler_projecao_populacional_municipio(anos = 2026:2036)
```

Os leitores aceitam filtros para evitar carregar UFs ou municipios que nao
serao usados:

```r
indicadores_pe <- ler_indicadores_matricula_observados_municipio(ufs = "PE")
populacao_pe <- ler_projecao_populacional_municipio(
  anos = 2026:2036,
  ufs = "PE"
)
```

Use as mesmas metas e os mesmos totais estaduais projetados para obter a
projecao municipal controlada:

```r
matriculas_municipio_projetadas <- projetar_matriculas_municipio(
  indicadores_observados = indicadores_municipio_observados,
  populacao = populacao_municipio_projetada,
  metas = metas,
  matriculas_uf = matriculas_etapa_projetadas,
  anos = 2026:2036,
  ano_base = 2025
)
```

Primeiro, o pacote calcula uma projecao preliminar para cada municipio. Depois,
para cada UF, etapa e ano, calcula o fator:

```text
FATOR_AJUSTE_UF =
  MATRICULAS_PROJETADAS_UF / SOMA_MATRICULAS_PRELIMINARES_MUNICIPIOS
```

Todas as projecoes municipais do grupo recebem o mesmo fator. A tabela final
preserva `MATRICULAS_PRELIMINARES`, `TOTAL_PRELIMINAR_UF`,
`TOTAL_CONTROLE_UF`, `FATOR_AJUSTE_UF`, `DESVIO_RELATIVO_UF` e
`TOTAL_MATRICULAS`, permitindo auditar o efeito do controle estadual. O target
`diagnostico_ajuste_matriculas_municipio` apresenta uma linha por UF, etapa e
ano, ordenada pelo maior desvio absoluto antes do controle.

A distribuicao municipal por dependencia administrativa e calculada depois do
controle pelos totais da UF. Para cada municipio e etapa, a participacao das
redes federal, estadual, municipal e privada observada em 2025 e aplicada aos
anos projetados. O fluxo inclui creche, pre-escola, anos iniciais, anos finais
e ensino medio; EJA e educacao especial permanecem fora do escopo.

Quando o municipio nao possui matriculas na etapa em 2025, a funcao usa a
participacao da UF e, se necessario, a participacao nacional. O target
`matriculas_rede_projetadas_municipio` preserva o total municipal antes do
rateio e os campos que identificam a origem da participacao utilizada.

## Desenvolvimento

Para atualizar os snapshots Parquet incluídos no pacote, configure o token do
MotherDuck, tenha o pacote `readxl` disponível para tratar o XLS de população
municipal e execute o script de preparação a partir da raiz do projeto:

```r
source("data-raw/gerar_dados_parquet.R")
```

O script gera:

```text
inst/extdata/matricula_faixaetaria.parquet
inst/extdata/matricula_faixaetaria_etapa.parquet
inst/extdata/projecao_populacional_ibge.parquet
inst/extdata/indicadores_matricula_observados_municipio.parquet
inst/extdata/projecao_populacional_municipio.parquet
```

Rode os testes a partir da raiz do projeto:

```r
testthat::test_dir("tests/testthat")
```

Ou execute a checagem do pacote:

```r
R CMD check .
```

Para um tutorial mais detalhado, consulte a vignette:

```r
vignette("instalacao-e-uso", package = "ofertaDemandaDocente")
```

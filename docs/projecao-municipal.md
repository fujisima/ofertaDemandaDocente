# Projeção municipal de população e matrículas

Este documento registra as decisões metodológicas, fontes de dados,
implementações e pendências relacionadas à projeção municipal no pacote
`ofertaDemandaDocente`.

## Objetivo

O objetivo é produzir estimativas de demanda por matrícula para todos os
municípios brasileiros, por etapa de ensino e ano, coerentes com:

- a projeção populacional das UFs;
- a projeção de matrículas das UFs;
- os indicadores municipais observados até 2025;
- a distribuição territorial e, futuramente, por dependência administrativa.

O principal uso previsto é o projeto
`teste_ia_planejamento_forca_de_trabalho`.

## Fontes no MotherDuck

### População estadual

Tabela:

```text
fujisima_db.marts.tb_projecao_populacional_ibge
```

Características:

- projeção por UF e idade simples;
- série de 2000 a 2070;
- projeção oficial por componentes demográficos;
- utilizada como controle das projeções municipais.

### População municipal observada

Arquivo de origem:

```text
s3://fujisima/ripsa/populacao_municipio_idade_2000_2025.parquet
```

Tabela analítica criada:

```text
fujisima_db.marts.tb_estimativa_populacional_municipio_idade
```

Características verificadas:

- 11.730.501 linhas;
- anos de 2000 a 2025;
- idades de 0 a 80;
- nenhuma chave duplicada;
- nenhum valor nulo ou negativo;
- 5.570 municípios até 2024;
- 5.571 municípios em 2025;
- o município adicional em 2025 tem código `5101837`.

Em 2025, a soma dos municípios coincide exatamente com a projeção da
respectiva UF em todas as combinações de UF e idade de 0 a 19.

### Matrículas municipais por etapa e faixa etária

Tabelas confirmadas:

```text
fujisima_db.marts.tb_educacao_basica_municipio_matricula_faixa_etaria
fujisima_db.marts.tb_educacao_basica_municipio_creche_faixa_etaria
fujisima_db.marts.tb_educacao_basica_municipio_preescola_faixa_etaria
fujisima_db.marts.tb_educacao_basica_municipio_anosiniciais_faixa_etaria
fujisima_db.marts.tb_educacao_basica_municipio_anosfinais_faixa_etaria
fujisima_db.marts.tb_educacao_basica_municipio_medio_faixa_etaria
```

Características verificadas:

- série de 2016 a 2025;
- uma linha por município e ano em cada tabela;
- nenhuma chave nula ou duplicada;
- 5.571 municípios em 2025;
- as somas municipais reproduzem exatamente as tabelas de UF em todas as
  etapas e anos avaliados.

### Matrículas por dependência administrativa

Para creche, pré-escola, anos iniciais e anos finais:

```text
fujisima_db.view.tb_educacao_basica_matricula_rede
```

A view contém:

- anos de 2016 a 2025;
- os 5.571 municípios;
- dependências federal, estadual, municipal e privada;
- total por município e etapa.

Para o ensino médio:

```text
fujisima_db.marts.tb_censo_escolar
```

Campos relevantes:

```text
NU_ANO_CENSO
CO_MUNICIPIO
NO_MUNICIPIO
TP_DEPENDENCIA
QT_MAT_MED
```

Cobertura disponível: 2023 a 2025. As somas por município e ano coincidem
exatamente com a tabela municipal de ensino médio no mesmo período.

Códigos de `TP_DEPENDENCIA`:

```text
1 = Federal
2 = Estadual
3 = Municipal
4 = Privada
```

## Projeção populacional municipal

### Classificação metodológica

O resultado não deve ser apresentado como projeção municipal oficial do IBGE.
Trata-se de uma projeção municipal controlada pela projeção da UF, com
participação etária municipal fixa no ano-base de 2025.

### Cálculo

Para município `m`, idade `i` e UF `u`:

```text
participacao(m, i, 2025) =
  populacao(m, i, 2025) / populacao(u, i, 2025)
```

Para cada ano futuro `t`:

```text
populacao_projetada(m, i, t) =
  participacao(m, i, 2025) * populacao_projetada(u, i, t)
```

Propriedades:

- reproduz exatamente a população municipal de 2025;
- a soma dos municípios reproduz a UF em cada ano e idade;
- preserva a dinâmica etária da projeção estadual;
- mantém fixa a participação municipal dentro da UF por idade;
- não modela diferenças futuras de migração entre municípios.

### Faixas escolares

Após a projeção por idade simples, a população é agregada em:

```text
CRE     0 a 3 anos
PRE     4 a 5 anos
AI      6 a 10 anos
AF      11 a 14 anos
EM      15 a 17 anos
POS_EM  18 a 19 anos
```

### Tabela materializada

```text
fujisima_db.marts.tb_projecao_populacional_municipio_idade
```

Características verificadas:

- 5.125.320 linhas;
- 5.571 municípios;
- idades de 0 a 19;
- anos de 2025 a 2070;
- nenhuma chave duplicada;
- nenhum nome ou valor populacional nulo;
- nenhuma população negativa;
- fechamento em 24.840 combinações de UF, ano e idade;
- maior diferença numérica de fechamento: aproximadamente `8,1e-10`.

## Projeção de matrículas municipais

### Fluxo proposto e implementado no pacote

```text
Matrículas municipais observadas de 2016 a 2025
                    +
População municipal projetada
                    ↓
Indicadores municipais observados em 2025
                    ↓
Trajetórias municipais até as metas de 2036
                    ↓
Matrículas municipais preliminares por etapa
                    ↓
Controle pelos totais projetados da UF
                    ↓
Matrículas municipais controladas
```

Os indicadores municipais seguem o mesmo racional usado para as UFs:

- taxa líquida de matrícula;
- taxa bruta de matrícula;
- matrículas na faixa adequada;
- matrículas avançadas;
- defasagem I;
- defasagem II.

### Fator de ajuste estadual

As projeções municipais preliminares são calculadas de forma individual. Para
garantir coerência hierárquica, aplica-se um controle por UF, etapa e ano.

Para UF `u`, etapa `e` e ano `t`:

```text
fator_ajuste(u, e, t) =
  matriculas_projetadas_uf(u, e, t) /
  soma_matriculas_preliminares_municipios(u, e, t)
```

Para cada município:

```text
matriculas_controladas(m, e, t) =
  matriculas_preliminares(m, e, t) * fator_ajuste(u, e, t)
```

Interpretação:

- fator maior que 1: eleva todas as projeções municipais do grupo;
- fator menor que 1: reduz todas as projeções municipais do grupo;
- fator igual a 1: a soma preliminar já coincide com a UF;
- o fator preserva a participação relativa dos municípios dentro do grupo;
- a soma final reproduz exatamente a projeção estadual.

Exemplo:

```text
Matrícula projetada da UF:                 10.000
Soma municipal preliminar:                  9.500
Fator:                              10.000 / 9.500
Fator:                                      1,05263

Município com projeção preliminar de 200:
Projeção controlada:                200 * 1,05263 = 210,526
```

O resultado mantém as seguintes colunas para auditoria:

```text
MATRICULAS_PRELIMINARES
TOTAL_CONTROLE_UF
FATOR_AJUSTE_UF
TOTAL_MATRICULAS
METODO_AJUSTE
TIPO_DADO
```

Se a soma municipal preliminar for zero e o controle da UF for positivo, a
função interrompe o cálculo, pois não existe distribuição municipal que possa
ser multiplicativamente ajustada.

### Estado atual

O motor de projeção de matrículas municipais está implementado e integrado ao
pipeline `targets`. Seus testes unitários passaram e o fluxo nacional de 2026
a 2036 foi executado com sucesso. O target
`diagnostico_ajuste_matriculas_municipio` ordena as combinações de UF, etapa e
ano pelo maior desvio relativo antes do controle.

Diagnóstico observado na execução nacional:

- mediana do desvio absoluto: aproximadamente `0,00196%`;
- percentil 90: aproximadamente `0,04591%`;
- percentil 95: aproximadamente `0,07684%`;
- percentil 99: aproximadamente `0,17647%`;
- maior desvio absoluto: aproximadamente `0,32542%`, no ensino médio do Acre
  em 2036.

Os fatores são residuais e não indicam combinações extremas. A projeção foi
materializada com sucesso no MotherDuck depois das validações locais de
integridade e fechamento hierárquico.

Tabela final materializada:

```text
fujisima_db.marts.tb_projecao_matricula_municipio
```

Para atualizar ou rematerializar a tabela a partir do target concluído, use:

```r
source("data-raw/materializar_projecao_matricula_municipio.R")
```

O script valida valores ausentes e negativos, unicidade das chaves e o
fechamento por UF, etapa e ano antes de substituir a tabela.

## Distribuição por dependência administrativa

### Método recomendado

Primeiro deve ser projetado o total de matrículas do município por etapa.
Somente depois esse total deve ser dividido entre dependências administrativas.

Para município `m`, etapa `e` e dependência `d`:

```text
participacao_dependencia(m, e, d) =
  matriculas_observadas(m, e, d) /
  matriculas_observadas_totais(m, e)
```

Para cada ano futuro:

```text
matriculas_dependencia(m, e, d, t) =
  participacao_dependencia(m, e, d) *
  matriculas_municipais_controladas(m, e, t)
```

Recomenda-se usar a razão entre as somas de 2023 a 2025, em vez de somente
2025, para reduzir oscilações em municípios pequenos:

```text
participacao_2023_2025 =
  soma_matriculas_dependencia_2023_2025 /
  soma_matriculas_totais_2023_2025
```

Fallback recomendado quando o município não possui matrículas na etapa:

1. último ano municipal com matrícula positiva;
2. participação da UF na etapa;
3. participação nacional na etapa.

Campos de auditoria sugeridos:

```text
METODO_PARTICIPACAO
PERIODO_REFERENCIA
FONTE_PARTICIPACAO
USOU_FALLBACK
NIVEL_FALLBACK
```

### Estado atual

A distribuição por dependência administrativa ainda não foi implementada nem
materializada. Essa etapa permanece deliberadamente fora do pipeline: a view
consolidada atende creche, pré-escola e ensino fundamental, enquanto o ensino
médio depende de fontes separadas que ainda não foram incorporadas às tabelas
e aos snapshots usados pelo pacote. A existência de dados de 2023 a 2025 em
`tb_censo_escolar` permite avaliar a composição recente, mas não substitui a
integração de uma entrada municipal padronizada por etapa e dependência.

Funções sugeridas:

```r
calcular_participacao_dependencia_municipio()
distribuir_matriculas_municipio_dependencia()
```

Tabelas sugeridas:

```text
fujisima_db.marts.tb_participacao_matricula_municipio_dependencia
fujisima_db.marts.tb_projecao_matricula_municipio_dependencia
```

## Funções implementadas no pacote

### Leitura

```r
ler_matricula_municipio_faixaetaria()
ler_matricula_municipio_faixaetaria_etapa()
ler_estimativa_populacional_municipio()
ler_estimativa_populacional_municipio_idade()
ler_projecao_populacional_uf_idade()
ler_projecao_populacional_municipio()
```

### População municipal

```r
projetar_populacao_municipal()
agregar_populacao_municipal_etapa()
```

### Matrículas municipais

```r
calcular_indicadores_matricula_observados_municipio()
projetar_indicadores_matricula_municipio()
compor_matriculas_etapa_projetadas_municipio()
controlar_projecao_matriculas_municipio()
projetar_matriculas_municipio()
```

## Uso no projeto de planejamento da força de trabalho

No projeto `teste_ia_planejamento_forca_de_trabalho`, instalar o pacote local:

```r
remotes::install_local(
  "../ofertaDemandaDocente",
  upgrade = "never"
)

library(ofertaDemandaDocente)
```

O projeto consumidor precisa disponibilizar `MOTHERDUCK_TOKEN` no ambiente.

Fluxo básico:

```r
matriculas_municipio <- ler_matricula_municipio_faixaetaria()

matriculas_municipio_etapa <-
  ler_matricula_municipio_faixaetaria_etapa()

populacao_municipio_observada <-
  ler_estimativa_populacional_municipio()

populacao_municipio_projetada <-
  ler_projecao_populacional_municipio(anos = 2026:2036)

indicadores_municipio_observados <-
  calcular_indicadores_matricula_observados_municipio(
    matriculas = matriculas_municipio_etapa,
    populacao = populacao_municipio_observada,
    matriculas_faixaetaria = matriculas_municipio,
    anos = 2016:2025
  )

matriculas_municipio_projetadas <- projetar_matriculas_municipio(
  indicadores_observados = indicadores_municipio_observados,
  populacao = populacao_municipio_projetada,
  metas = metas,
  matriculas_uf = matriculas_etapa_projetadas,
  anos = 2026:2036,
  ano_base = 2025
)
```

As variáveis `metas` e `matriculas_etapa_projetadas` devem ser produzidas pelo
fluxo estadual existente no pacote.

## Validações realizadas

- inspeção estrutural das fontes no S3 e MotherDuck;
- fechamento da população municipal observada com a UF em 2025;
- fechamento da população municipal projetada com a UF em 2025–2070;
- fechamento das matrículas municipais observadas com as tabelas estaduais;
- validação do ensino médio por dependência contra a tabela municipal;
- testes unitários da projeção populacional e do controle de matrículas
  municipais executados pelo usuário com sucesso;
- execução do fluxo nacional de matrículas municipais para 2026–2036;
- inspeção dos fatores de ajuste por UF, etapa e ano;
- validação de chaves, valores e fechamento antes da materialização;
- materialização da projeção municipal de matrículas no MotherDuck.

## Pendências

1. Incorporar as tabelas do ensino médio à entrada municipal padronizada por
   etapa e dependência.
2. Implementar a distribuição por dependência administrativa.
3. Definir se a participação por dependência será fixa em 2025 ou suavizada em
   2023–2025.
4. Definir cenários de mudança futura na composição por dependência.
5. Integrar a saída final ao planejamento da força de trabalho docente.

## Convenções importantes

- Não tratar a projeção municipal como projeção oficial do IBGE.
- Não arredondar durante os cálculos; arredondar apenas para apresentação.
- Preservar sempre valores preliminares, fatores de ajuste e valores finais.
- Usar o mesmo cenário e as mesmas metas nas projeções estadual e municipal.
- Validar o fechamento hierárquico após qualquer mudança metodológica.

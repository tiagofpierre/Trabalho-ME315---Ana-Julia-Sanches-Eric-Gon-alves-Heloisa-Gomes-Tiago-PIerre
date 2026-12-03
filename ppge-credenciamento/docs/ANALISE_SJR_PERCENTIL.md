# Análise: valor SJR × percentil na área

Gerado por `scripts/comparar_metricas.R` em 02/12/2026 a partir de `data/sjr.sqlite`.

> **Decisão do professor (02/12/2026):** a nota da revista é o **valor da coluna SJR**, e vale o maior valor entre os anos do período de análise (max{X1, …, Xn}). O sistema usa essa regra desde a versão 1.2. Esta análise fica como registro de como as duas leituras se comparam e do impacto da decisão.

## 1. Escala da coluna SJR

| Ano | Periódicos com SJR | Mínimo | 1º quartil | Mediana | 3º quartil | Máximo | SJR ≥ 0,25 | SJR ≥ 1,25 |
|---|---|---|---|---|---|---|---|---|
| 2019 | 29.973 | 0,100 | 0,140 | 0,281 | 0,655 | 88,192 | 53,9% | 10,1% |
| 2020 | 32.219 | 0,100 | 0,139 | 0,263 | 0,626 | 62,937 | 51,7% | 9,6% |
| 2021 | 26.846 | 0,100 | 0,168 | 0,345 | 0,711 | 56,204 | 61,2% | 10,6% |
| 2022 | 26.817 | 0,100 | 0,175 | 0,354 | 0,725 | 86,091 | 62,0% | 10,5% |
| 2023 | 28.023 | 0,100 | 0,177 | 0,355 | 0,731 | 106,094 | 61,8% | 10,8% |
| 2024 | 29.383 | 0,100 | 0,179 | 0,359 | 0,747 | 145,004 | 62,3% | 11,1% |
| 2025 | 30.161 | 0,100 | 0,181 | 0,360 | 0,744 | 104,065 | 62,7% | 11,0% |

O valor SJR é um indicador de prestígio por documento, **sem limite superior** e com piso de 0,100 nos arquivos. O percentil é uma posição relativa entre 0 e 1 dentro de cada área.

## 2. Quem pontua em cada definição (periódicos elegíveis, período-base 2022–2025)

Para cada periódico do tipo *journal* ou *trade journal*: maior percentil (entre áreas e anos) e maior valor SJR (entre anos).

| | SJR ≥ 0,25 | SJR < 0,25 | Total |
|---|---|---|---|
| **pct < 0,25** | 56 | 5.130 | 5.186 |
| **pct ≥ 0,25** | 21.179 | 4.942 | 26.121 |

- Pontuam pelo percentil: **83,4%** dos 31.307 periódicos; pelo valor SJR: **67,8%**.
- 4.942 periódicos pontuam pelo percentil e **deixam de pontuar** pelo valor SJR; 56 fazem o inverso.
- Um único artigo em periódico com SJR ≥ 1,25 já atinge sozinho a soma mínima pelo valor SJR (13,3% dos periódicos elegíveis); pelo percentil, nenhum artigo isolado chega a 1,25 (máximo 1,0).
- Correlação de Spearman entre maior percentil e maior SJR: 0,89 (as duas medidas andam juntas, mas em escalas diferentes).

## 3. Exemplos (período 2022–2025)

| Periódico | Maior percentil | Pontua? | Maior SJR | Pontua? |
|---|---|---|---|---|
| Journal of Applied Statistics | 0,6074 | sim | 0,552 | sim |
| Brazilian Journal of Chemical Engineering | 0,3810 | sim | 0,369 | sim |
| Journal of Cleaner Production | 0,9556 | sim | 2,174 | sim |
| Applied Energy | 0,9831 | sim | 2,907 | sim |
| Materials Research | 0,4438 | sim | 0,334 | sim |
| Revista Escola de Minas | 0,1870 | não | 0,191 | não |
| Gestao e Producao | 0,3091 | sim | 0,246 | não |
| Engenharia Sanitaria e Ambiental | 0,2346 | não | 0,226 | não |
| Pesquisa Operacional | 0,3096 | sim | 0,289 | sim |
| REM - International Engineering Journal | 0,2542 | sim | 0,220 | não |

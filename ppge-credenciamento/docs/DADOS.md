# Dados de periódicos: origem, cobertura e lacunas

## Origem

Todos os dados de periódicos vêm de arquivos **SCImago Journal Rank (SJR)** fornecidos pelo professor, um arquivo CSV por área temática (*Subject Area*) e ano. Os arquivos originais ficam **sem nenhuma alteração** em `data-raw/sjr/`. O arquivo `data-raw/sjr/MANIFESTO.csv` registra, para cada CSV:
- o nome, o ano e a área;
- a assinatura MD5 e o tamanho;
- o número de linhas;
- o lote, a origem e as datas de recebimento e de incorporação.

| Lote | Origem | Recebido em | Conteúdo | Incorporados |
|---|---|---|---|---|
| 1 | `Trabalho - Banco de Dados.zip` | 29/11/2026 | 135 CSVs: 2021–2025 × 27 áreas | 135 |
| 2 | `Trabalho - Banco de Dados pt 2.zip` | 02/12/2026 | 189 CSVs: 2019–2025 × 27 áreas | **54** (2019 e 2020) |

### Diagnóstico do lote 2

- **Formato:** igual ao do lote 1. CSV com separador `;`, vírgula decimal, codificação UTF-8 sem BOM e as mesmas 26 colunas. A coluna `Total Docs. (AAAA)` traz o ano correspondente.
- **Duplicados:** os 135 arquivos de 2021–2025 são **idênticos byte a byte** (mesmo MD5) aos do lote 1. Foram **ignorados**, sem cópia nem dupla importação.
- **Novos:** 54 arquivos de **2019 e 2020** (27 áreas cada), com 128.095 linhas e 10.668 periódicos que só aparecem nesses anos (descontinuados ou reindexados depois).
- **Validação:** ranking sequencial em todos os arquivos, linhas sem SJR sempre agrupadas no fim e nenhum periódico repetido dentro de um ranking. Título, tipo e ISSN de cada periódico são consistentes entre os anos. Os valores de SJR de 2019 e 2020 são diferentes dos de outros anos (não são cópias).
- **Problema encontrado:** a linha 6.047 de `scimagojr 2019 Subject Area - Medicine.csv` (revista *Wei sheng yan jiu*) tem aspas sem escape no nome da editora, o que impede a leitura padrão. A investigação mostrou que o problema também existe nos arquivos de 2021–2025: são 339 linhas em 110 arquivos, todas em nomes de editora, em todos os anos. Nos arquivos antigos, o leitor anterior removia as aspas sem avisar. Isso não afetava nenhuma classificação. Ver "Regra de leitura" abaixo.
- **Garantia de não alteração:** após incorporar o lote 2, todas as posições, tamanhos de ranking, valores SJR, quartis, títulos e ISSNs de 2021–2025 ficaram **idênticos** aos do banco anterior. As únicas diferenças são 28 nomes de editora, que agora aparecem com as aspas corretas. Há testes automatizados para isso (`test-banco.R`).

## Cobertura atual

| Ano | Áreas | Linhas (posições) | Linhas com SJR | Periódicos distintos | Lote |
|---|---|---|---|---|---|
| 2019 | 27 | 62.092 | 53.247 | 35.060 | 2 |
| 2020 | 27 | 66.003 | 57.132 | 37.452 | 2 |
| 2021 | 27 | 53.850 | 45.277 | 31.950 | 1 |
| 2022 | 27 | 51.599 | 45.315 | 30.645 | 1 |
| 2023 | 27 | 51.909 | 47.339 | 30.815 | 1 |
| 2024 | 27 | 51.758 | 49.575 | 30.642 | 1 |
| 2025 | 27 | 51.470 | 50.937 | 30.412 | 1 |
| **Total** | 27 | **388.681** | | **44.038** | |

## Lacunas conhecidas

1. **Anos anteriores a 2019 não existem.** Exemplos para uma solicitação em 2026:
   - período-base: 2022–2025, totalmente coberto;
   - uma licença-parentalidade ou PcD: 2020–2025, totalmente coberto;
   - duas licenças-parentalidade: 2018–2025, **sem dados para 2018**;
   - duas parentalidades + PcD + licença médica: começa em 2015, sem dados para 2015–2018.

   A tela de resultado e o relatório avisam quais anos do período não têm dados. Para artigos publicados nesses anos, vale a maior nota do periódico nos anos do período que estão na base. Para cobrir esses anos, basta incorporar os CSVs correspondentes (ver abaixo).
2. **Linhas sem SJR:** em cada arquivo, alguns periódicos aparecem sem valor de SJR, no fim do arquivo e em ordem alfabética. Eles não têm posição de ranking e não pontuam no ano em questão. São mais numerosos em 2019–2021 (cerca de 8.600 a 8.900 por ano) do que em 2025 (533).
3. **Fontes sem ISSN:** 8.220 fontes não têm ISSN no Scimago (o arquivo traz `-`). Dessas, 8.209 são anais de congresso (`conference and proceedings`), que já não contam como periódico. Só podem ser identificadas pelo nome.
4. **ISSN compartilhado:** 4 ISSNs aparecem em dois registros diferentes (ex.: *New Carbon Materials*, *Proceedings of IEEE Sensors*). O sistema usa a maior nota entre eles e emite um alerta.
5. **Nota da revista:** por decisão do professor, a nota é o valor da coluna `SJR` (9ª coluna; 3 casas decimais, vírgula decimal). Vale o maior valor entre os anos do período de análise. O valor é único por periódico e ano, igual em todas as áreas, e fica na tabela `periodico_ano` (visão `vw_nota_sjr`). Periódicos sem SJR num ano não têm nota naquele ano.

Todas as inconsistências encontradas na importação ficam registradas na tabela `inconsistencia_importacao` do banco.

## Regra de leitura dos CSVs

Alguns nomes de editora vêm com aspas internas sem escape, por exemplo `"Publishing House "O-Kratkoe""`. Os títulos usam o escape correto (`""`). O leitor (`ler_csv_scimago()` em `R/importacao_sjr.R`) aplica esta regra:

> Um campo entre aspas começa logo após `;` (ou no início da linha) e termina na aspa seguida de `;` (ou do fim da linha). Dentro dele, `""` vale como uma aspa, e uma aspa isolada é texto.

Linhas que não seguem essa estrutura (campos a mais ou a menos, aspas que não fecham) **interrompem a importação** com a indicação da linha. Nada é "adivinhado". O número de linhas lidas com essa regra fica registrado por arquivo.

## Como incorporar novos arquivos no futuro

1. Coloque os CSVs novos numa pasta qualquer (pode ser o ZIP descompactado).
2. Na raiz do projeto, execute:
   ```bash
   Rscript scripts/incorporar_lote_sjr.R "<pasta_dos_arquivos>" "<descrição da origem>" AAAA-MM-DD
   ```
   O script valida cada arquivo e, para cada um:
   - se já existe arquivo idêntico para o mesmo ano e área: **ignora**;
   - se é um ano ou área novo: **copia sem alteração** e registra no manifesto;
   - se há conteúdo diferente para um ano e área que já existem, ou conteúdo idêntico com outro nome: **recusa o lote inteiro** (nada é copiado).
3. Reconstrua o banco: `Rscript scripts/construir_banco.R` (≈ 30 s). A construção recusa arquivos alterados depois do registro, arquivos sem registro e arquivos duplicados.
4. Rode os testes: `Rscript tests/executar_testes.R`. Os testes do banco real esperam os números atuais; se novos anos forem incluídos, atualize-os em `tests/testthat/test-banco.R`.

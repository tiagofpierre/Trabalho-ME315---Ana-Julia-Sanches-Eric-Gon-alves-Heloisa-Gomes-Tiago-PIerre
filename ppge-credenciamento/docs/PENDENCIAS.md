# Decisões, pendências e limitações

Atualizado em 02/12/2026, versão 1.3. **Todas as regras foram confirmadas pelo professor.**

Este documento separa:
- o que vem do **regulamento**;
- o que foi **confirmado pelo professor**;
- o que foi **decidido pelo grupo**;
- o que é **decisão técnica** do desenvolvimento.

Tudo está parametrizado em `R/config.R`. As regras confirmadas são fixas no código.

---

## 1. Regras confirmadas pelo professor (implementadas e testadas)

| Tema | Regra confirmada | Testes |
|---|---|---|
| **Nota da revista** | É o **valor da coluna SJR** dos arquivos do Scimago. Vale o **maior valor entre todos os anos do período de análise**: p<sub>i</sub> = max{X<sub>1</sub>, …, X<sub>n</sub>}, não o do ano de publicação. | `test-avaliacao.R`: "[CONFIRMADO] a nota é o maior SJR…", "o SJR é o mesmo em todas as áreas…", limites e somas |
| **Período-base** | Os 4 **anos civis completos** anteriores ao ano da solicitação. Qualquer data de 2026 → 2022 a 2025, com a janela terminando em 31/12 do ano anterior. | `test-periodo.R`: "período-base [CONFIRMADO]…" |
| **Parentalidade** | **Cumulativa:** cada licença válida acrescenta 50% do período-base (+2 anos). Duas licenças: +4 anos. | `test-periodo.R` e `test-avaliacao.R`: uma, duas e três licenças |
| **PcD** | +50% do período-base (+2 anos; 6 anos no total). "Cinco anos" era erro de digitação. **Várias condições são cumulativas** (ex.: docente PcD e dependente PcD → +4 anos). | `test-periodo.R`: "PcD [CONFIRMADO]…" (duas regras); `test-avaliacao.R` |
| **Ampliação fracionária** | O ano parcialmente coberto **entra** no período. Ex.: licença médica de 6 meses → janela a partir de 01/07/2021 → 2021 entra. | `test-periodo.R`: "[CONFIRMADO] ampliação fracionária…" |
| **Quais licenças contam** | Só as que caem **dentro do período de análise**. Se uma ampliação estender o período e nele surgir outra licença, ela também conta (**cascata**). O sistema recalcula o período até estabilizar, e a ordem de cadastro não altera o resultado. | `test-periodo.R` e `test-avaliacao.R`: "…(cascata)" |
| **Licenças no mesmo período** | **Não se somam: contam uma única vez.** Duas licenças-parentalidade com datas sobrepostas valem +2 anos (se forem encostadas, sem sobreposição, valem +4). Dias de licença médica que coincidem com uma licença-parentalidade ou com outra licença médica não são somados de novo: conta só a parte fora da outra licença. | `test-periodo.R`: "…no mesmo período contam uma vez", "licença médica no mesmo período da parentalidade…", "licenças médicas sobrepostas…" |
| **O que conta como publicação** | **Só os artigos do Lattes do docente**, completos e publicados em periódicos do SJR (`journal` ou `trade journal`). Book series, anais de congresso, resumos e artigos apenas aceitos (no prelo) **não contam**. | `test-avaliacao.R`: "[CONFIRMADO] só artigos de periódicos contam…" |

### Como interpretamos duas expressões

- **"Últimos quatro anos" (nota da revista).** Entendemos como os anos do **período de análise**: 4 anos ou mais, se houver ampliação. Isso segue a resposta "max{X<sub>1</sub>, …, X<sub>n</sub>}" e o regulamento ("ao longo dos … anos do período de avaliação"). Ex.: com uma licença-parentalidade, o período é 2020–2025 e a nota é o maior SJR entre esses 6 anos.
- **PcD do próprio docente cadastrada duas vezes** *(decisão técnica)*. Conta uma vez, porque é a mesma pessoa. Cônjuge e dependentes contam por condição (dois dependentes → +4 anos).

### O que mudou em relação à versão anterior

- **O percentil calculado a partir da posição (Rank) deixou de ser usado.** A nota passou a ser o valor SJR. Com isso, revistas com SJR abaixo de 0,25 deixam de pontuar, e um único artigo com SJR ≥ 1,25 pode atender ao critério sozinho. Detalhes e números em [`ANALISE_SJR_PERCENTIL.md`](ANALISE_SJR_PERCENTIL.md).
- **Exemplos fictícios, novos resultados:**
  - Ana: 4,1620, atende;
  - Bruno sem licença: 0,0000, não atende;
  - Bruno com uma licença-parentalidade: 3,9490, atende.

## 2. Pendências restantes

Nenhuma regra acadêmica está pendente. Duas interpretações adotadas, para conferência:
- **Licença médica que começa antes do período e termina dentro dele:** conta a duração integral (descontados os dias coincidentes com outra licença).
- **Licença-parentalidade x licença médica no mesmo período:** a parentalidade vale +2 anos e os dias coincidentes da licença médica é que são descontados, porque a parentalidade não tem duração a descontar.

## 3. Decisões do grupo (sem mudança)

- Seleção **automática** das 4 publicações de maior nota (o docente não indica artigos).
- Ampliações de situações diferentes são **somadas**.
- Cada ocorrência é cadastrada com suas próprias datas.

## 4. Decisões técnicas e limitações

| Item | Situação |
|---|---|
| **Exatidão** | O SJR tem 3 casas decimais. As notas são tratadas como milésimos inteiros, e a comparação com 0,25 e 1,25 é exata. Ex.: 0,250 + 0,283 + 0,283 + 0,434 = 1,250 atende, embora o ponto flutuante calcule 1,2499999999999998 (há teste). |
| **Base SJR de 2019 a 2025** | Não há arquivos anteriores a 2019. Períodos ampliados que começam antes disso têm anos sem dados; a tela avisa, e a nota é o maior SJR nos anos que existem. Ver [`DADOS.md`](DADOS.md). |
| **Correspondência de periódicos** | Por ISSN (impresso ou eletrônico, de qualquer ano). Se não houver correspondência, pelo nome exato, com aviso "conferir". |
| **ISSN em dois registros** | O sistema usa o maior SJR entre eles e emite um alerta. |
| **Leitura dos CSVs** | 339 linhas, em 110 arquivos, têm aspas sem escape em nomes de editora. O leitor aplica uma regra explícita e testada, sem alterar os arquivos. |
| **Ano de publicação** | O Lattes informa só o ano do artigo. |
| **Sem autenticação** | Qualquer pessoa com o link pode avaliar. Nada é armazenado, e o resultado não substitui a homologação pela coordenação. |

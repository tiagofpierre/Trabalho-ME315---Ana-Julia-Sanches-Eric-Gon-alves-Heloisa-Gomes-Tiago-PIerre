# Sistema de Credenciamento Docente — PPGE

Aplicativo desenvolvido em R, Shiny e SQLite para apoiar a avaliação de credenciamento docente no PPGE.

O sistema lê o currículo Lattes em XML, considera licenças e condições especiais, consulta os dados das revistas no SJR e informa se o docente atende aos critérios de pontuação.

## Equipe e links

- Aplicativo: https://klgrdr-tiago-pierre0fernandes.shinyapps.io/credenciamento-ppge/
- Repositório: https://github.com/tiagofpierre/Trabalho-ME315-Ana-Julia-Sanches-Eric-Gon-alves-Heloisa-Gomes-Tiago-Pierre
- Integrantes: Ana Julia Sanches, Eric Gonçalves, Heloisa Gomes, Tiago Pierre
- Disciplina / professor: ME315 / Carlos Trucios

## O que o sistema faz

1. Recebe o currículo Lattes em XML ou ZIP.

2. Identifica artigos publicados em periódicos.

3. Calcula o período de avaliação, considerando licenças.

4. Consulta a nota SJR das revistas.

5. Seleciona automaticamente as quatro publicações com maior nota.

6. Exibe a pontuação, o período analisado, os artigos considerados e o resultado do credenciamento.

## Regras principais

- São consideradas até quatro publicações.
- A soma das notas deve ser igual ou superior a 1,25.
- Cada artigo só pontua se a revista tiver nota SJR de pelo menos 0,25.
- A nota usada é o maior valor SJR da revista no período de avaliação.
- O período-base corresponde aos quatro anos civis anteriores à solicitação.
- Cada licença-parentalidade acrescenta dois anos ao período.
- Licença médica acrescenta o tempo correspondente à sua duração.
- PcD ou condição equivalente acrescenta dois anos por condição.

## Como usar o aplicativo

1. Clique em Iniciar avaliação.
2. Envie o XML ou ZIP exportado da Plataforma Lattes.
3. Informe a data da solicitação e, se necessário, as licenças.
4. Clique para calcular o resultado.
5. Consulte os artigos selecionados, a pontuação e os alertas gerados pelo sistema.
6. Baixe o relatório, se necessário.

> O PDF do Lattes não é aceito. Na Plataforma Lattes, use a opção de exportação em XML.

## Privacidade

O sistema utiliza apenas os dados necessários para a avaliação: nome, data de atualização e artigos do currículo. O arquivo enviado é apagado após a leitura e não é gravado no banco de dados.

## Estrutura do projeto

- app.R: inicia o aplicativo Shiny.
- ENTREGA.R: ajuda a testar, publicar o app e enviar o projeto ao GitHub.
- R/: contém os códigos principais:
  - config.R: regras e parâmetros da avaliação.
  - lattes.R: leitura dos arquivos XML ou ZIP do Lattes.
  - periodo.R: cálculo do período de avaliação e das licenças.
  - avaliacao.R: seleção dos artigos e cálculo da pontuação.
  - db.R: consultas ao banco SQLite.
  - importacao_sjr.R: criação e atualização do banco com os dados SJR.
  - app_ui.R e app_server.R: interface e funcionamento do aplicativo.
  - relatorio.R: geração do relatório para download.
- data/sjr.sqlite: banco de dados utilizado pelo aplicativo.
- data-raw/sjr/: arquivos originais das avaliações SJR.
- exemplos/: currículos fictícios para testar o sistema.
- www/: imagens, logotipos e estilos visuais do aplicativo.
- docs/: documentação complementar do projeto.

# =============================================================================
# ui_paginas.R — Conteúdo das abas "Consultar periódico" e "Regras e metodologia"
# =============================================================================

ui_detalhe_periodico <- function(det, cfg) {
  tags <- htmltools::tags
  info <- det$info
  if (!nrow(info)) return(NULL)
  anos <- det$anos
  resumo <- lapply(seq_len(nrow(anos)), function(i) tags$tr(
    tags$td(anos$ano[i]),
    tags$td(if (is.na(anos$sjr[i])) "sem SJR" else tags$b(formatar_numero(anos$sjr[i], 3))),
    tags$td(anos$melhor_quartil[i] %||% "—")))
  # exemplo: nota numa solicitação feita no ano seguinte ao último ano da base
  ultimos <- utils::tail(anos[!is.na(anos$sjr), ], 4)
  aceito <- info$tipo %in% cfg$elegibilidade$tipos_fonte_aceitos
  bslib::card(class = "mt-3",
    bslib::card_header(shiny::icon("book-open"), info$titulo),
    tags$div(class = "kpis-mini mb-3",
      tags$span("ISSN: ", tags$b(if (length(det$issn)) paste(formatar_issn(det$issn), collapse = ", ") else "não informado")),
      tags$span("Tipo: ", tags$b(info$tipo)),
      if (!is.na(info$editora) && nzchar(info$editora)) tags$span("Editora: ", tags$b(info$editora)),
      if (!is.na(info$pais) && nzchar(info$pais)) tags$span("País: ", tags$b(info$pais))),
    if (!aceito) tags$div(class = "nota-pendencia mb-3", shiny::icon("triangle-exclamation"),
      sprintf(" Fontes do tipo “%s” não são consideradas periódicos para o credenciamento.", info$tipo)),
    bslib::layout_columns(col_widths = c(5, 7),
      tags$div(
        tags$div(class = "fw-semibold mb-1", "Nota SJR por ano"),
        tags$table(class = "table table-sm pequeno",
          tags$thead(tags$tr(tags$th("Ano"), tags$th("SJR (nota)"), tags$th("Melhor quartil"))),
          tags$tbody(resumo)),
        if (nrow(ultimos)) tags$div(class = "nota-info pequeno",
          sprintf("Numa avaliação com período %d–%d, a nota desta revista seria %s (maior SJR do período, em %d).",
                  min(ultimos$ano), max(ultimos$ano), formatar_numero(max(ultimos$sjr), 3),
                  as.integer(ultimos$ano[which.max(ultimos$sjr)])))),
      tags$div(tags$div(class = "fw-semibold mb-1", "Posição em cada ranking de área (informativo)"),
               DT::DTOutput("tabela_ranking_periodico", fill = FALSE)))
  )
}

ui_regras <- function(cfg, banco) {
  tags <- htmltools::tags
  orig <- function(tipo) switch(tipo,
    reg = tags$span(class = "origem reg", "REGULAMENTO"),
    conf = tags$span(class = "origem grupo", "CONFIRMADO PELO PROFESSOR"),
    grupo = tags$span(class = "origem grupo", "DECISÃO DO GRUPO"),
    tec = tags$span(class = "origem tec", "DECISÃO TÉCNICA"),
    pend = tags$span(class = "origem pend", "PENDENTE"))
  lc <- cfg$licencas; el <- cfg$elegibilidade
  tags$div(class = "conteudo",
    tags$h2("Regras e metodologia"),
    tags$p(class = "texto-suave", "Como o sistema aplica o regulamento de credenciamento. Cada regra indica sua origem: ",
           orig("reg"), orig("conf"), orig("grupo"), orig("tec")),
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(bslib::card_header(shiny::icon("calculator"), "Critério de pontuação"),
        tags$dl(class = "regra",
          tags$dt(orig("reg"), "Fórmula"),
          tags$dd(htmltools::HTML("Σ<sub>i=1..4</sub> p<sub>i</sub>·I(p<sub>i</sub> ≥ 0,25) ≥ 1,25 no período de análise.")),
          tags$dt(orig("conf"), "Nota p", tags$sub("i")),
          tags$dd(htmltools::HTML("Valor da <b>coluna SJR</b> da revista nos arquivos do Scimago. Vale o <b>maior valor entre todos os anos do período</b>: p<sub>i</sub> = max{X<sub>1</sub>, …, X<sub>n</sub>}, não necessariamente o do ano de publicação. O valor SJR é o mesmo em todas as áreas em que a revista aparece.")),
          tags$dt(orig("conf"), "O que conta"),
          tags$dd("Só artigos completos, publicados em periódicos indexados no SJR, registrados no Lattes do docente. ",
                  "Não contam: book series, anais de congresso, resumos e artigos apenas aceitos (no prelo)."),
          tags$dt(orig("grupo"), "Seleção dos artigos"),
          tags$dd("O sistema escolhe automaticamente as 4 publicações elegíveis de maior nota; o docente não indica artigos."),
          tags$dt(orig("tec"), "Exatidão"),
          tags$dd("O SJR tem 3 casas decimais; as notas são comparadas como milésimos inteiros, sem arredondamento que altere o resultado."))),
      bslib::card(bslib::card_header(shiny::icon("calendar-plus"), "Período e ampliações"),
        tags$dl(class = "regra",
          tags$dt(orig("conf"), "Período-base"),
          tags$dd(sprintf("Os %d anos civis completos anteriores ao ano da solicitação; a janela termina em 31/12 do ano anterior. ", cfg$periodo$anos_base),
                  "Solicitação em qualquer data de 2026 → 2022 a 2025."),
          tags$dt(orig("conf"), "Parentalidade"),
          tags$dd("+50% do período-base (+2 anos) para CADA licença válida. Duas licenças → +4 anos."),
          tags$dt(orig("conf"), "PcD (docente, cônjuge ou dependente)"),
          tags$dd("+50% do período-base (+2 anos) para CADA condição (total de 6 anos com uma condição). ",
                  "A menção a “cinco anos” no regulamento era erro de digitação. A condição do próprio docente conta uma vez.", orig("tec")),
          tags$dt(orig("reg"), "Licença médica"),
          tags$dd("+ tempo equivalente à duração da licença."),
          tags$dt(orig("conf"), "Licenças no mesmo período"),
          tags$dd("Não se somam: contam uma única vez. Duas licenças-parentalidade com datas sobrepostas valem +2 anos; ",
                  "dias de licença médica que coincidem com outra licença não são somados de novo."),
          tags$dt(orig("grupo"), "Várias situações"),
          tags$dd("Ampliações de categorias diferentes são somadas (ex.: parentalidade + licença médica de 6 meses = +2 anos e 6 meses)."),
          tags$dt(orig("conf"), "Ampliação fracionária"),
          tags$dd("Quando a ampliação não é um número inteiro de anos, o ano parcialmente coberto entra no período."),
          tags$dt(orig("conf"), "Quais licenças contam"),
          tags$dd("Só as que caem no período de análise. Se uma ampliação estender o período e nele houver outra licença, ela também conta; o período é recalculado até estabilizar.")))
    ),
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(bslib::card_header(shiny::icon("database"), "Base de dados"),
        tags$p(sprintf("Ranking SCImago Journal Rank (SJR) de %d a %d, %d áreas temáticas, %s periódicos e %s posições de ranking, importados dos arquivos fornecidos pelo professor.",
                       min(banco$anos), max(banco$anos), banco$n_areas, format(banco$n_periodicos, big.mark = ".", decimal.mark = ","),
                       format(banco$n_rankings, big.mark = ".", decimal.mark = ","))),
        if (!is.null(banco$lotes)) tags$p(class = "pequeno", tags$b("Origem: "), banco$lotes),
        tags$p(class = "texto-suave pequeno", "Banco gerado em ", banco$construido_em %||% "—", ". Anos anteriores a ",
               min(banco$anos), " não estão na base."),
        tags$details(tags$summary("Áreas incluídas"), tags$p(class = "pequeno mt-2", paste(banco$areas, collapse = " · ")))),
      bslib::card(bslib::card_header(shiny::icon("shield-halved"), "Privacidade e segurança (LGPD)"),
        tags$ul(class = "pequeno mb-0",
          tags$li("Finalidade única: avaliar os critérios de credenciamento. Nenhum dado é usado para outro fim."),
          tags$li("Minimização: do currículo são lidos apenas o nome, a data de atualização e os artigos."),
          tags$li("Sem armazenamento: o arquivo é apagado do servidor logo após a leitura; os dados ficam só na sessão do usuário e somem ao fechar a página."),
          tags$li("Isolamento: cada acesso tem sua própria sessão; uma pessoa não vê dados de outra."),
          tags$li("Banco somente leitura e consultas parametrizadas: a aplicação não consegue alterar a base SJR."),
          tags$li("Uploads validados: tamanho, tipo real do arquivo, conteúdo de .zip e estrutura do XML (sem acesso à rede nem entidades externas).")))
    )
  )
}

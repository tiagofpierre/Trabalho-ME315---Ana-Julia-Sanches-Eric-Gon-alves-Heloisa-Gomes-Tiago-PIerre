# =============================================================================
# ui_resultado.R — Componentes da página de resultado
# =============================================================================

TEXTO_VEREDITO <- list(
  atende     = list(rotulo = "Resultado da avaliação", titulo = "Atende aos critérios de credenciamento",
                    icone = "circle-check"),
  nao_atende = list(rotulo = "Resultado da avaliação", titulo = "Não atende aos critérios de credenciamento",
                    icone = "circle-xmark")
)

ui_veredito <- function(av) {
  tags <- htmltools::tags
  r <- av$cenarios$principal
  v <- TEXTO_VEREDITO[[av$veredito]]
  escala <- max(2, r$soma * 1.1)
  pct <- min(100, 100 * r$soma / escala)
  marca <- 100 * r$minimo / escala
  tags$div(class = paste("veredito", av$veredito), role = "status",
    tags$div(class = "icone-grande", shiny::icon(v$icone)),
    tags$div(
      tags$div(class = "rotulo", v$rotulo),
      tags$h2(v$titulo),
      tags$div(class = "quem", av$nome, " · solicitação em ", formatar_data(r$periodo$data_solicitacao))
    ),
    tags$div(class = "placar",
      tags$div(class = "valor", fmt(r$soma)),
      tags$div(class = "de", "pontos · mínimo exigido ", fmt(r$minimo, 2)),
      tags$div(class = "medidor", `aria-hidden` = "true",
        tags$div(class = "preenchido", style = sprintf("width:%.1f%%", pct)),
        tags$div(class = "marca", style = sprintf("left:%.1f%%", marca), tags$span("1,25"))))
  )
}

ui_indicadores <- function(r) {
  vb <- function(titulo, valor, icone, tema, rodape = NULL) {
    htmltools::tags$div(class = paste("kpi", if (tema != "light") tema),
      htmltools::tags$div(class = "kpi-topo", htmltools::tags$span(class = "kpi-icone", shiny::icon(icone)),
                          htmltools::tags$span(class = "kpi-titulo", titulo)),
      htmltools::tags$div(class = "kpi-valor", valor),
      if (!is.null(rodape)) htmltools::tags$div(class = "kpi-rodape", rodape))
  }
  htmltools::tags$div(class = "kpis mt-3",
    vb("Pontuação obtida", fmt(r$soma), "award", if (r$atende) "success" else "danger",
       if (r$atende) "Critério atingido" else sprintf("Faltam %s pontos", fmt(r$falta))),
    vb("Mínimo exigido", fmt(r$minimo, 2), "scale-balanced", "light", "Soma de até 4 artigos"),
    vb("Publicações no currículo", r$n_total, "book-open", "light",
       sprintf("%d no período de avaliação", r$n_no_periodo)),
    vb("Elegíveis no SJR", r$n_elegiveis, "file-circle-check", "light",
       sprintf("%d com nota SJR ≥ 0,25", r$n_elegiveis_acima_minimo)),
    vb("Artigos que pontuam", sprintf("%d de %d", r$n_pontuando, nrow(r$selecionadas)), "ranking-star", "light",
       "Entre os selecionados")
  )
}

ui_linha_tempo <- function(per, anos_db) {
  tags <- htmltools::tags
  todos <- sort(unique(c(per$anos, per$anos_base)))
  tags$div(
    tags$div(class = "linha-tempo", lapply(todos, function(a) {
      cls <- if (!a %in% anos_db) "sem-dados" else if (a %in% per$anos_base) "base" else "extra"
      tags$span(class = paste("ano", cls), title = if (!a %in% anos_db) "Sem dados SJR na base" else NULL, a)
    })),
    tags$div(class = "legenda",
      tags$span(tags$i(class = "q", style = "background:#235F77"), "Período-base"),
      if (any(!per$anos %in% per$anos_base)) tags$span(tags$i(class = "q", style = "background:#780002"), "Ampliação"),
      if (any(!todos %in% anos_db)) tags$span(tags$i(class = "q", style = "border:1px dashed #5B6B7F"), "Ano sem dados SJR na base"))
  )
}

ui_tabela_ocorrencias <- function(oc) {
  tags <- htmltools::tags
  if (is.null(oc) || nrow(oc) == 0) return(tags$p(class = "texto-suave pequeno mb-0", "Nenhuma licença ou condição especial informada."))
  tags$table(class = "table table-sm align-middle mb-0 pequeno",
    tags$thead(tags$tr(tags$th("Ocorrência"), tags$th("Período"), tags$th("Efeito"))),
    tags$tbody(lapply(seq_len(nrow(oc)), function(i) tags$tr(
      tags$td(rotulo_tipo(oc$tipo[i])),
      tags$td(if (is.na(oc$inicio[i]) && is.na(oc$fim[i])) "Contínua" else
        paste(formatar_data(oc$inicio[i]), "a", formatar_data(oc$fim[i]))),
      tags$td(if (oc$considerada[i]) tags$span(class = "text-success fw-semibold", oc$acrescimo[i]) else
        tags$span(class = "text-warning", oc$motivo[i]))))))
}

ui_periodo <- function(r, anos_db) {
  tags <- htmltools::tags
  per <- r$periodo
  bslib::card(class = "mt-3",
    bslib::card_header(shiny::icon("calendar-plus"), "Período de avaliação"),
    bslib::layout_columns(col_widths = c(4, 4, 4),
      tags$div(tags$div(class = "texto-suave pequeno", "Período-base (4 anos civis completos)"),
               tags$div(class = "fs-5 fw-bold text-primary", paste(range(per$anos_base), collapse = "–")),
               tags$div(class = "pequeno", formatar_data(per$inicio_base), " a ", formatar_data(per$fim_janela))),
      tags$div(tags$div(class = "texto-suave pequeno", "Ampliação"),
               tags$div(class = "fs-5 fw-bold text-primary", if (per$ampliacao_meses + per$ampliacao_dias > 0) paste("+", per$ampliacao_texto) else "Nenhuma"),
               tags$div(class = "pequeno", if (nrow(per$componentes)) paste(per$componentes$categoria, collapse = " + ") else "Sem licenças consideradas")),
      tags$div(tags$div(class = "texto-suave pequeno", "Período ajustado (anos considerados)"),
               tags$div(class = "fs-5 fw-bold text-primary", paste(range(per$anos), collapse = "–")),
               tags$div(class = "pequeno", formatar_data(per$inicio_ajustado), " a ", formatar_data(per$fim_janela),
                        " · ", per$duracao_total_texto))
    ),
    ui_linha_tempo(per, anos_db),
    if (nrow(per$componentes)) tags$div(class = "mt-2",
      tags$div(class = "fw-semibold mb-1", "Justificativa da ampliação"),
      tags$ul(class = "pequeno mb-2", lapply(seq_len(nrow(per$componentes)), function(i)
        tags$li(tags$b(per$componentes$categoria[i], ": "), "+", formatar_duracao(per$componentes$meses[i], per$componentes$dias[i]),
                " — ", per$componentes$descricao[i])))),
    ui_tabela_ocorrencias(per$ocorrencias),
    if (length(r$anos_sem_dados)) tags$div(class = "nota-pendencia mt-2", shiny::icon("triangle-exclamation"),
      sprintf(" A base SJR fornecida não tem dados para %s. Para os artigos desses anos, a nota é a maior obtida pelo periódico nos demais anos do período.",
              paste(r$anos_sem_dados, collapse = ", "))),
    tags$p(class = "texto-suave pequeno mt-2 mb-0",
      "O período-base é formado pelos quatro anos civis completos anteriores ao ano da solicitação. ",
      "Quando a ampliação não é um número inteiro de anos, o ano parcialmente coberto entra no período. ",
      "Só contam licenças dentro do período de análise, inclusive as que caem no período já ampliado.")
  )
}

meta_nota <- function(s, i) {
  sprintf("Nota = maior SJR do período: %s (%d) · SJR por ano: %s",
          formatar_numero(s$nota[i], 3), as.integer(s$p_ano[i]), s$sjr_por_ano[i])
}

ui_selecionadas <- function(r) {
  tags <- htmltools::tags
  s <- r$selecionadas
  corpo <- if (nrow(s) == 0) {
    tags$div(class = "vazio", shiny::icon("circle-info"),
             " Nenhuma publicação elegível foi encontrada no período. Verifique a lista completa abaixo para entender o motivo de cada exclusão.")
  } else {
    lapply(seq_len(nrow(s)), function(i) {
      ok <- s$atinge_minimo[i]
      tags$div(class = paste("artigo-sel", if (!ok) "nao-pontua"),
        tags$div(class = "posicao", i),
        tags$div(
          tags$div(class = "tit", s$titulo[i]),
          tags$div(class = "meta",
            tags$b(s$periodico_sjr[i]), " · ", s$ano[i],
            if (!is.na(s$issn[i])) paste0(" · ISSN ", formatar_issn(s$issn[i])),
            if (identical(s$metodo[i], "Título")) tags$span(class = "badge-status st-alerta ms-1", "identificado pelo nome")),
          tags$div(class = "meta", meta_nota(s, i))),
        tags$div(class = "pontos",
          tags$div(class = "v", fmt(s$pontos[i] %||% 0)),
          tags$div(class = "pequeno", if (ok) tags$span(class = "text-success", shiny::icon("check"), " ≥ 0,25: pontua") else
            tags$span(class = "text-danger", shiny::icon("xmark"), " < 0,25: não pontua")))
      )
    })
  }
  bslib::card(class = "mt-3",
    bslib::card_header(shiny::icon("ranking-star"),
      if (nrow(s) < 4) sprintf("Publicações selecionadas (%d disponível(is) — menos de 4 elegíveis)", nrow(s)) else
        "As 4 publicações de maior pontuação"),
    corpo)
}

ui_calculo <- function(r) {
  tags <- htmltools::tags
  s <- r$selecionadas
  termos <- if (nrow(s)) vapply(seq_len(nrow(s)), function(i)
    if (s$atinge_minimo[i]) fmt(s$nota[i]) else sprintf("0 <span class='texto-suave'>(%s &lt; 0,25)</span>", fmt(s$nota[i])), "") else "0"
  sinal <- if (r$atende) "≥" else "<"
  bslib::card(class = "mt-3",
    bslib::card_header(shiny::icon("calculator"), "Como o resultado foi calculado"),
    tags$div(class = "conta", htmltools::HTML(sprintf(
      "Σ p<sub>i</sub>·I(p<sub>i</sub> ≥ 0,25) = %s = <b>%s</b> %s 1,25 → <span class='%s'>%s</span>",
      paste(termos, collapse = " + "), fmt(r$soma), sinal, if (r$atende) "ok" else "nok",
      if (r$atende) "ATENDE" else "NÃO ATENDE"))),
    tags$ul(class = "pequeno mt-3 mb-0",
      tags$li(htmltools::HTML(paste0(
        "<b>p<sub>i</sub></b> é a nota da revista: o <b>maior valor da coluna SJR</b> entre todos os anos do período de análise, ",
        "p<sub>i</sub> = max{X<sub>1</sub>, …, X<sub>n</sub>}, em que X<sub>k</sub> é o SJR no ano k (",
        paste(range(r$periodo$anos), collapse = "–"), ")."))),
      tags$li("Somente artigos completos, publicados em periódicos indexados no SJR e dentro do período, são elegíveis."),
      tags$li("O sistema escolhe automaticamente as 4 publicações elegíveis de maior nota; notas abaixo de 0,25 não somam pontos."),
      tags$li("A comparação com 0,25 e 1,25 é exata (o SJR tem 3 casas decimais). Os valores exibidos são truncados em 4 casas."))
  )
}

ui_alertas <- function(r) {
  tags <- htmltools::tags
  al <- alertas_avaliacao(r)
  if (!nrow(al)) return(NULL)
  bslib::card(class = "mt-3",
    bslib::card_header(shiny::icon("triangle-exclamation"), sprintf("Alertas e possíveis inconsistências (%d)", nrow(al))),
    tags$p(class = "texto-suave pequeno", "Pontos que merecem conferência no currículo Lattes. Nenhuma pontuação é atribuída por estimativa."),
    lapply(seq_len(nrow(al)), function(i) tags$div(class = "alerta-item", shiny::icon("triangle-exclamation"),
      tags$div(tags$div(al$alerta[i]),
               tags$div(class = "ref", sprintf("Publicação nº %d: %s", al$id[i], al$titulo[i])))))
  )
}

dados_tabela_publicacoes <- function(r) {
  p <- r$publicacoes
  if (!nrow(p)) return(data.frame())
  # selecionadas primeiro, depois demais elegíveis (por pontuação), depois o restante
  grupo <- ifelse(p$selecionada, 1, ifelse(p$status == STATUS$elegivel, 2, 3))
  p <- p[order(grupo, ifelse(is.na(p$ordem), Inf, p$ordem), p$status, -ifelse(is.na(p$ano), 0, p$ano)), ]
  esc <- function(x) htmltools::htmlEscape(ifelse(is.na(x), "—", x))
  data.frame(
    `Nº` = p$id,
    Ano = ifelse(is.na(p$ano), "—", p$ano),
    `Título` = esc(p$titulo),
    `Periódico (Lattes)` = esc(p$periodico),
    ISSN = ifelse(is.na(p$issn), esc(p$issn_informado), formatar_issn(p$issn)),
    `Periódico no SJR` = esc(ifelse(is.na(p$periodico_sjr), "—", paste0(p$periodico_sjr, ifelse(p$metodo == "Título", " (pelo nome)", "")))),
    `Nota SJR (máx.)` = ifelse(is.na(p$nota), "—", formatar_numero(p$nota, 3)),
    `Ano da nota` = ifelse(is.na(p$p_ano), "—", as.integer(p$p_ano)),
    `Situação` = vapply(seq_len(nrow(p)), function(i) badge_status(p$status[i], p$selecionada[i]), ""),
    check.names = FALSE, stringsAsFactors = FALSE)
}

tabela_publicacoes_dt <- function(r) {
  d <- dados_tabela_publicacoes(r)
  DT::datatable(d, escape = FALSE, rownames = FALSE, selection = "none",
    style = "default", class = "display compact hover stripe", fillContainer = FALSE,
    options = dt_opcoes_pt(pageLength = 10, order = list(),
      columnDefs = list(list(className = "dt-center", targets = c(0, 1, 6, 7)),
                        list(width = "28%", targets = 2))))
}

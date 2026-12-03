# =============================================================================
# relatorio.R — Relatório HTML autocontido da avaliação (para download/impressão)
# -----------------------------------------------------------------------------
# Gerado sob demanda e entregue diretamente ao navegador do usuário; o servidor
# não guarda cópia. Pode ser impresso ou salvo em PDF pelo próprio navegador.
# =============================================================================

CSS_RELATORIO <- "
body{font-family:Inter,Segoe UI,Roboto,Arial,sans-serif;color:#1F2A37;max-width:960px;margin:24px auto;padding:0 20px;line-height:1.45}
h1{font-family:Georgia,serif;color:#780002;font-size:24px;margin:0}
h2{font-family:Georgia,serif;color:#780002;font-size:18px;border-bottom:2px solid #D4D8DE;padding-bottom:4px;margin-top:28px}
.cabecalho{display:flex;align-items:center;gap:16px;border-bottom:3px solid #780002;padding-bottom:12px}
.cabecalho img{height:64px}
.sub{color:#5B6B7F;font-size:13px}
.veredito{padding:16px 18px;border-radius:12px;color:#fff;margin:18px 0}
.atende{background:#1E7B53}.nao_atende{background:#780002}
.veredito b{font-size:20px}
table{border-collapse:collapse;width:100%;font-size:12.5px;margin-top:8px}
th{background:#235F77;color:#fff;text-align:left;padding:6px 8px;font-weight:600}
td{border-bottom:1px solid #E3E8EF;padding:6px 8px;vertical-align:top}
tr.sel td{background:#E2EEF3}
.conta{font-family:Consolas,monospace;background:#F4F6F9;border:1px solid #E3E8EF;border-radius:8px;padding:10px 12px}
.nota{background:#FDF3E1;border-left:4px solid #9A6412;padding:8px 12px;border-radius:6px;font-size:13px}
.rodape{color:#5B6B7F;font-size:11.5px;margin-top:30px;border-top:1px solid #E3E8EF;padding-top:10px}
@media print{body{margin:0}.veredito{-webkit-print-color-adjust:exact;print-color-adjust:exact}th{-webkit-print-color-adjust:exact;print-color-adjust:exact}}
"

gerar_relatorio_html <- function(av, banco = NULL) {
  tags <- htmltools::tags
  r <- av$cenarios$principal
  per <- r$periodo
  v <- TEXTO_VEREDITO[[av$veredito]]
  s <- r$selecionadas
  p <- r$publicacoes
  al <- alertas_avaliacao(r)

  linha_sel <- function(i) tags$tr(
    tags$td(i), tags$td(s$titulo[i]), tags$td(s$periodico_sjr[i]),
    tags$td(if (is.na(s$issn[i])) "—" else formatar_issn(s$issn[i])), tags$td(s$ano[i]),
    tags$td(sprintf("%s (%d)", formatar_numero(s$nota[i], 3), as.integer(s$p_ano[i]))),
    tags$td(s$sjr_por_ano[i]),
    tags$td(if (s$atinge_minimo[i]) "Sim" else "Não"), tags$td(fmt(s$pontos[i])))

  termos <- if (nrow(s)) vapply(seq_len(nrow(s)), function(i) if (s$atinge_minimo[i]) fmt(s$nota[i]) else "0", "") else "0"

  logo <- caminho_app("www", "logo-unicamp.png")
  logo_src <- if (file.exists(logo))
    paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(logo, "raw", file.size(logo)))) else NULL

  corpo <- tags$body(
      tags$div(class = "cabecalho",
        if (!is.null(logo_src)) tags$img(src = logo_src, alt = "Unicamp"),
        tags$div(
          tags$h1("Relatório de avaliação — Credenciamento Docente PPGE"),
          tags$div(class = "sub", "Gerado em ", format(av$gerado_em, "%d/%m/%Y às %H:%M"),
                   " · Data da solicitação: ", formatar_data(per$data_solicitacao)))),
      tags$div(class = paste("veredito", av$veredito),
        tags$div(v$rotulo), tags$b(v$titulo),
        tags$div(sprintf("Pesquisador(a): %s · Pontuação: %s (mínimo %s)", av$nome, fmt(r$soma), fmt(r$minimo, 2)))),

      tags$h2("Período de avaliação"),
      tags$table(
        tags$tr(tags$th("Período-base"), tags$th("Ampliação"), tags$th("Período ajustado")),
        tags$tr(
          tags$td(sprintf("%s a %s (anos %s)", formatar_data(per$inicio_base), formatar_data(per$fim_janela),
                          paste(range(per$anos_base), collapse = "–"))),
          tags$td(if (per$ampliacao_meses + per$ampliacao_dias > 0) per$ampliacao_texto else "Nenhuma"),
          tags$td(sprintf("%s a %s (anos %s)", formatar_data(per$inicio_ajustado), formatar_data(per$fim_janela),
                          paste(range(per$anos), collapse = "–"))))),
      if (nrow(per$ocorrencias)) tags$table(
        tags$tr(tags$th("Ocorrência"), tags$th("Início"), tags$th("Término"), tags$th("Efeito")),
        lapply(seq_len(nrow(per$ocorrencias)), function(i) { o <- per$ocorrencias[i, ]; tags$tr(
          tags$td(rotulo_tipo(o$tipo)), tags$td(formatar_data(o$inicio)), tags$td(formatar_data(o$fim)),
          tags$td(if (o$considerada) o$acrescimo else o$motivo)) })),
      if (length(r$anos_sem_dados)) tags$p(class = "nota",
        sprintf("Anos do período sem dados na base SJR fornecida: %s.", paste(r$anos_sem_dados, collapse = ", "))),

      tags$h2(sprintf("Publicações selecionadas (%d)", nrow(s))),
      if (nrow(s)) tags$table(
        tags$tr(tags$th("#"), tags$th("Título"), tags$th("Periódico (SJR)"), tags$th("ISSN"), tags$th("Ano"),
                tags$th("Nota (maior SJR, ano)"), tags$th("SJR por ano"), tags$th("≥ 0,25"), tags$th("Pontos")),
        lapply(seq_len(nrow(s)), linha_sel)) else tags$p("Nenhuma publicação elegível no período."),

      tags$h2("Cálculo"),
      tags$div(class = "conta", htmltools::HTML(sprintf("Σ p<sub>i</sub>·I(p<sub>i</sub> ≥ 0,25) = %s = %s %s 1,25",
        paste(termos, collapse = " + "), fmt(r$soma), if (r$atende) "≥" else "<"))),
      tags$p(class = "sub", "p_i = nota da revista = maior valor da coluna SJR entre os anos do período (max{X1, ..., Xn}). ",
             "Comparação exata em milésimos; valores truncados em 4 casas."),

      tags$h2(sprintf("Todas as publicações do currículo (%d)", nrow(p))),
      tags$table(
        tags$tr(tags$th("Nº"), tags$th("Ano"), tags$th("Título"), tags$th("Periódico (Lattes)"), tags$th("ISSN"),
                tags$th("Nota SJR"), tags$th("Situação")),
        lapply(seq_len(nrow(p)), function(i) tags$tr(class = if (p$selecionada[i]) "sel" else NULL,
          tags$td(p$id[i]), tags$td(ifelse(is.na(p$ano[i]), "—", p$ano[i])), tags$td(p$titulo[i] %||% "—"),
          tags$td(p$periodico[i] %||% "—"),
          tags$td(if (!is.na(p$issn[i])) formatar_issn(p$issn[i]) else (p$issn_informado[i] %||% "—")),
          tags$td(if (is.na(p$nota[i])) "—" else formatar_numero(p$nota[i], 3)),
          tags$td(if (p$selecionada[i]) "Selecionada" else p$status[i])))),

      if (nrow(al)) htmltools::tagList(
        tags$h2(sprintf("Alertas (%d)", nrow(al))),
        tags$ul(lapply(seq_len(nrow(al)), function(i) tags$li(sprintf("Nº %d — %s", al$id[i], al$alerta[i]))))),

      tags$div(class = "rodape",
        "Fonte dos dados: arquivos SCImago Journal Rank (SJR) fornecidos ao PPGE",
        if (!is.null(banco)) sprintf(" — anos %s, %d áreas, %s periódicos.", paste(range(banco$anos), collapse = "–"),
                                     banco$n_areas, format(banco$n_periodicos, big.mark = ".", decimal.mark = ",")),
        tags$br(),
        "Relatório gerado automaticamente pelo Sistema de Credenciamento Docente PPGE. Resultado sujeito à homologação ",
        "pela coordenação do programa. Pontos do regulamento ainda pendentes de definição estão documentados em docs/PENDENCIAS.md.")
  )
  # o <head> é montado à mão: htmltools move tags$head para fora do texto renderizado
  paste0('<!DOCTYPE html>\n<html lang="pt-BR">\n<head>\n<meta charset="utf-8">\n',
         '<meta name="viewport" content="width=device-width, initial-scale=1">\n',
         '<title>', htmltools::htmlEscape(paste("Avaliação de credenciamento —", av$nome)), '</title>\n',
         '<style>', CSS_RELATORIO, '</style>\n</head>\n', as.character(corpo), '\n</html>\n')
}


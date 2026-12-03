# =============================================================================
# app_server.R — Lógica da aplicação
# -----------------------------------------------------------------------------
# Isolamento entre usuários: todo o estado (currículo, licenças, resultado)
# vive em reactiveValues da sessão. O único recurso compartilhado entre
# sessões é a conexão SOMENTE LEITURA com o banco SJR e a lista de títulos.
# =============================================================================

.recursos <- new.env(parent = emptyenv())

obter_recursos <- function(caminho = caminho_banco_padrao()) {
  if (is.null(.recursos$con) || !DBI::dbIsValid(.recursos$con)) {
    .recursos$con <- conectar_banco(caminho)
    .recursos$cache <- carregar_titulos(.recursos$con)
    .recursos$banco <- resumo_banco(.recursos$con)
  }
  .recursos
}

liberar_recursos <- function() {
  if (!is.null(.recursos$con) && DBI::dbIsValid(.recursos$con)) DBI::dbDisconnect(.recursos$con)
  .recursos$con <- NULL
}

EXEMPLOS <- list(
  atende  = c("exemplos", "lattes_exemplo_atende.zip"),
  licenca = c("exemplos", "lattes_exemplo_licenca.xml")
)

app_server <- function(input, output, session) {
  rec <- obter_recursos()
  con <- rec$con
  banco <- rec$banco
  cfg <- config_regras()
  ids_etapas <- vapply(ETAPAS, `[[`, "", "id")

  estado <- shiny::reactiveValues(
    etapa = "inicio", curriculo = NULL, erro_upload = NULL,
    ocorrencias = ocorrencias_vazias(), prox_id = 1L, msg_oc = NULL,
    resultado = NULL
  )

  # --------------------------------------------------------- navegação
  etapa_maxima <- shiny::reactive({
    if (!is.null(estado$resultado)) "resultado"
    else if (!is.null(estado$curriculo)) "licencas"
    else if (estado$etapa != "inicio") "curriculo"
    else "inicio"
  })

  ir <- function(etapa) {
    estado$etapa <- etapa
    bslib::nav_select("etapas", etapa, session = session)
    session$sendCustomMessage("rolar_topo", list())
  }

  output$stepper <- shiny::renderUI(stepper_ui(estado$etapa, etapa_maxima()))

  shiny::observeEvent(input$ir_etapa, {
    alvo <- input$ir_etapa
    if (alvo %in% ids_etapas && match(alvo, ids_etapas) <= match(etapa_maxima(), ids_etapas)) ir(alvo)
  })
  shiny::observeEvent(input$iniciar, ir("curriculo"))
  shiny::observeEvent(input$voltar_inicio, ir("inicio"))
  shiny::observeEvent(input$ir_licencas, ir("licencas"))
  shiny::observeEvent(input$voltar_curriculo, ir("curriculo"))
  shiny::observeEvent(input$voltar_licencas, ir("licencas"))
  shiny::observeEvent(input$nova_avaliacao, {
    estado$curriculo <- NULL; estado$erro_upload <- NULL; estado$resultado <- NULL
    estado$ocorrencias <- ocorrencias_vazias(); estado$msg_oc <- NULL
    session$sendCustomMessage("limpar_upload", list())
    ir("curriculo")
  })

  output$selo_base <- shiny::renderUI(htmltools::tags$span(class = "selo-base",
    shiny::icon("database"), sprintf(" Base SJR %d–%d", min(banco$anos), max(banco$anos))))

  output$faixa_info_inicio <- shiny::renderUI(htmltools::tags$div(class = "faixa-info",
    htmltools::tags$div(shiny::icon("database"), htmltools::tags$div(
      htmltools::tags$b("Base de periódicos"), htmltools::tags$br(),
      sprintf("SJR %d–%d · %d áreas · %s periódicos", min(banco$anos), max(banco$anos), banco$n_areas,
              format(banco$n_periodicos, big.mark = ".", decimal.mark = ",")))),
    htmltools::tags$div(shiny::icon("scale-balanced"), htmltools::tags$div(
      htmltools::tags$b("Regras transparentes"), htmltools::tags$br(),
      "Cada ponto da avaliação é explicado e pode ser conferido.")),
    htmltools::tags$div(shiny::icon("shield-halved"), htmltools::tags$div(
      htmltools::tags$b("Privacidade (LGPD)"), htmltools::tags$br(),
      "O currículo não é armazenado; só o necessário é lido."))))

  # ------------------------------------------------------ currículo
  processar_curriculo <- function(caminho, nome) {
    cv <- shiny::withProgress(message = "Lendo o currículo Lattes…", value = 0.4, {
      tryCatch(ler_curriculo_lattes(caminho, nome, cfg),
        erro_usuario = function(e) e,
        error = function(e) {
          message("[credenciamento] falha na leitura do currículo: ", class(e)[1])
          structure(class = c("erro_usuario", "error", "condition"), list(
            message = "Não foi possível processar o arquivo. Confirme que é o XML exportado pela Plataforma Lattes.",
            call = NULL))
        })
    })
    estado$resultado <- NULL
    if (inherits(cv, "error")) {
      estado$curriculo <- NULL
      estado$erro_upload <- conditionMessage(cv)
      shiny::showNotification(conditionMessage(cv), type = "error", duration = 8)
      return(invisible(FALSE))
    }
    estado$curriculo <- cv
    estado$erro_upload <- NULL
    shiny::showNotification(sprintf("Currículo de %s lido: %d artigo(s) encontrado(s).", cv$nome, nrow(cv$artigos)),
                            type = "message", duration = 4)
    invisible(TRUE)
  }

  shiny::observeEvent(input$arquivo_lattes, {
    f <- input$arquivo_lattes
    shiny::req(f)
    on.exit(unlink(f$datapath), add = TRUE)   # o arquivo enviado é apagado logo após a leitura
    processar_curriculo(f$datapath, f$name)
  })

  usar_exemplo <- function(qual) {
    session$sendCustomMessage("limpar_upload", list())
    caminho <- do.call(caminho_app, as.list(EXEMPLOS[[qual]]))
    if (processar_curriculo(caminho, basename(caminho))) ir("curriculo")
  }
  shiny::observeEvent(input$usar_exemplo_inicio, usar_exemplo("atende"))
  shiny::observeEvent(input$usar_exemplo_1, usar_exemplo("atende"))
  shiny::observeEvent(input$usar_exemplo_2, usar_exemplo("licenca"))

  output$msg_upload <- shiny::renderUI({
    if (is.null(estado$erro_upload)) return(NULL)
    htmltools::tags$div(class = "alert alert-danger mt-3 mb-0 pequeno", role = "alert",
                        shiny::icon("circle-xmark"), " ", estado$erro_upload)
  })

  output$resumo_curriculo <- shiny::renderUI({
    cv <- estado$curriculo
    if (is.null(cv)) return(NULL)
    a <- cv$artigos
    n_pub <- sum(a$situacao == "publicado"); n_ac <- sum(a$situacao == "aceito")
    anos <- a$ano[!is.na(a$ano)]
    desatualizado <- !is.na(cv$data_atualizacao) && as.numeric(Sys.Date() - cv$data_atualizacao) > 365
    bslib::card(class = "mt-3",
      bslib::card_header(shiny::icon("file-circle-check"), "Currículo recebido"),
      htmltools::tags$div(class = "resumo-cv",
        htmltools::tags$div(class = "avatar", iniciais(cv$nome)),
        htmltools::tags$div(
          htmltools::tags$div(class = "fs-5 fw-semibold", cv$nome),
          htmltools::tags$div(class = "texto-suave pequeno", "Última atualização do Lattes: ",
                              formatar_data(cv$data_atualizacao))),
        htmltools::tags$div(class = "kpis-mini ms-md-auto",
          htmltools::tags$span(htmltools::tags$b(n_pub), " artigos publicados"),
          if (n_ac) htmltools::tags$span(htmltools::tags$b(n_ac), " aceitos"),
          if (length(anos)) htmltools::tags$span("de ", htmltools::tags$b(min(anos)), " a ", htmltools::tags$b(max(anos))))),
      if (desatualizado) htmltools::tags$div(class = "nota-pendencia mt-3", shiny::icon("triangle-exclamation"),
        " O currículo foi atualizado há mais de um ano. Publicações recentes podem não estar incluídas."),
      if (nrow(a) == 0) htmltools::tags$div(class = "nota-pendencia mt-3", shiny::icon("triangle-exclamation"),
        " Nenhum artigo em periódico foi encontrado neste currículo. A avaliação resultará em pontuação zero."),
      if (nrow(a)) htmltools::tags$details(class = "mt-3",
        htmltools::tags$summary(class = "fw-semibold", sprintf("Ver os %d artigos identificados", nrow(a))),
        DT::DTOutput("tabela_artigos_cv", fill = FALSE))
    )
  })

  output$tabela_artigos_cv <- DT::renderDT({
    a <- estado$curriculo$artigos
    shiny::req(nrow(a) > 0)
    d <- data.frame(Ano = a$ano, `Título` = a$titulo, `Periódico` = a$periodico,
                    ISSN = ifelse(is.na(a$issn), a$issn_informado, formatar_issn(a$issn)),
                    Natureza = a$natureza, `Situação` = ifelse(a$situacao == "aceito", "Aceito", "Publicado"),
                    check.names = FALSE)
    DT::datatable(d, rownames = FALSE, selection = "none",
                  style = "default", class = "display compact hover stripe", fillContainer = FALSE,
                  options = dt_opcoes_pt(pageLength = 5, order = list(list(0, "desc"))))
  })

  output$botao_ir_licencas <- shiny::renderUI({
    if (is.null(estado$curriculo)) return(NULL)
    shiny::actionButton("ir_licencas", "Continuar", icon = shiny::icon("arrow-right"), class = "btn-primary btn-lg")
  })

  # ------------------------------------------------------- licenças
  shiny::observeEvent(input$adicionar_ocorrencia, {
    tp <- input$tipo_ocorrencia
    usa_datas <- !grepl("^pcd_", tp) || isTRUE(input$pcd_informar_datas)
    ini <- if (usa_datas) ler_data(input$oc_inicio) else as.Date(NA)
    fim <- if (usa_datas) ler_data(input$oc_fim) else as.Date(NA)
    erro <- if (!grepl("^pcd_", tp) && (is.na(ini) || is.na(fim))) "Informe as datas de início e de término."
      else if (!is.na(ini) && !is.na(fim) && fim < ini) "A data de término deve ser igual ou posterior à de início."
      else NULL
    if (!is.null(erro)) {
      estado$msg_oc <- list(tipo = "danger", texto = erro)
      return()
    }
    estado$ocorrencias <- rbind(estado$ocorrencias,
      data.frame(id = estado$prox_id, tipo = tp, inicio = ini, fim = fim, stringsAsFactors = FALSE))
    estado$prox_id <- estado$prox_id + 1L
    estado$msg_oc <- list(tipo = "success", texto = paste(rotulo_tipo(tp), "adicionada."))
    atualizar_data(session, "oc_inicio"); atualizar_data(session, "oc_fim")
  })

  shiny::observeEvent(input$remover_ocorrencia, {
    estado$ocorrencias <- estado$ocorrencias[estado$ocorrencias$id != input$remover_ocorrencia, , drop = FALSE]
    estado$msg_oc <- NULL
  })

  # alterações nas licenças ou na data invalidam o resultado anterior
  data_solicitacao <- shiny::reactive(ler_data(input$data_solicitacao))

  shiny::observeEvent(list(estado$ocorrencias, data_solicitacao()), {
    estado$resultado <- NULL
  }, ignoreInit = TRUE)

  output$msg_ocorrencia <- shiny::renderUI({
    m <- estado$msg_oc
    if (is.null(m)) return(NULL)
    htmltools::tags$div(class = sprintf("alert alert-%s mt-2 mb-0 py-2 pequeno", m$tipo), m$texto)
  })

  periodo_previa <- shiny::reactive({
    d <- data_solicitacao()
    shiny::req(!is.na(d))
    tryCatch(calcular_periodo(d, estado$ocorrencias, cfg), error = function(e) NULL)
  })

  output$lista_ocorrencias <- shiny::renderUI({
    oc <- estado$ocorrencias
    if (nrow(oc) == 0) return(htmltools::tags$div(class = "vazio",
      shiny::icon("circle-info"), " Nenhuma ocorrência informada. Se não houve licenças nem condições especiais, ",
      "basta clicar em ", htmltools::tags$b("Calcular resultado"), "."))
    per <- periodo_previa()
    htmltools::tagList(lapply(seq_len(nrow(oc)), function(i) {
      info <- if (!is.null(per)) per$ocorrencias[per$ocorrencias$id == oc$id[i], ] else NULL
      efeito <- if (is.null(info) || !nrow(info)) NULL else if (info$considerada) info$acrescimo else info$motivo
      cat_cls <- categoria_tipo(oc$tipo[i])
      htmltools::tags$div(class = "ocorrencia",
        htmltools::tags$div(class = paste("tipo-icone", cat_cls), icone_tipo(oc$tipo[i])),
        htmltools::tags$div(class = "corpo",
          htmltools::tags$div(class = "titulo", rotulo_tipo(oc$tipo[i])),
          htmltools::tags$div(class = "detalhe",
            if (is.na(oc$inicio[i]) && is.na(oc$fim[i])) "Condição contínua (sem datas)" else
              paste(formatar_data(oc$inicio[i]), "a", formatar_data(oc$fim[i]))),
          if (!is.null(efeito)) htmltools::tags$div(class = paste("acrescimo", if (!isTRUE(info$considerada)) "nao"), efeito)),
        htmltools::tags$button(class = "btn-remover", type = "button", title = "Remover", `aria-label` = "Remover ocorrência",
          onclick = sprintf("Shiny.setInputValue('remover_ocorrencia', %d, {priority: 'event'})", as.integer(oc$id[i])),
          shiny::icon("trash-can")))
    }))
  })

  output$previa_periodo <- shiny::renderUI({
    per <- periodo_previa()
    if (is.null(per)) return(htmltools::tags$p(class = "texto-suave", "Informe uma data de solicitação válida."))
    htmltools::tagList(
      bslib::layout_columns(col_widths = c(4, 4, 4),
        htmltools::tags$div(htmltools::tags$div(class = "texto-suave pequeno", "Período-base"),
          htmltools::tags$div(class = "numero", paste(range(per$anos_base), collapse = "–")),
          htmltools::tags$div(class = "pequeno", "4 anos")),
        htmltools::tags$div(htmltools::tags$div(class = "texto-suave pequeno", "Ampliação"),
          htmltools::tags$div(class = "numero", if (per$ampliacao_meses + per$ampliacao_dias > 0) paste0("+", per$ampliacao_texto) else "—")),
        htmltools::tags$div(htmltools::tags$div(class = "texto-suave pequeno", "Anos considerados"),
          htmltools::tags$div(class = "numero", paste(range(per$anos), collapse = "–")),
          htmltools::tags$div(class = "pequeno", per$duracao_total_texto))),
      ui_linha_tempo(per, banco$anos)
    )
  })

  # -------------------------------------------------------- avaliação
  shiny::observeEvent(input$calcular, {
    if (is.null(estado$curriculo)) {
      shiny::showNotification("Envie o currículo Lattes antes de calcular.", type = "warning")
      ir("curriculo"); return()
    }
    if (is.na(data_solicitacao())) {
      shiny::showNotification("Informe uma data de solicitação válida.", type = "warning")
      return()
    }
    res <- shiny::withProgress(message = "Avaliando publicações…", detail = "Consultando o ranking SJR", value = 0.3, {
      r <- tryCatch(
        avaliar_credenciamento(estado$curriculo, data_solicitacao(), estado$ocorrencias, con, cfg, rec$cache),
        erro_usuario = function(e) e,
        error = function(e) {
          message("[credenciamento] falha na avaliação: ", conditionMessage(e))
          structure(class = c("erro_usuario", "error", "condition"),
                    list(message = "Ocorreu um erro inesperado ao calcular a avaliação. Tente novamente.", call = NULL))
        })
      shiny::setProgress(1)
      r
    })
    if (inherits(res, "error")) {
      shiny::showNotification(conditionMessage(res), type = "error", duration = 8)
      return()
    }
    estado$resultado <- res
    ir("resultado")
  })

  output$resultado_ui <- shiny::renderUI({
    av <- estado$resultado
    if (is.null(av)) return(htmltools::tags$div(class = "vazio", "Nenhuma avaliação calculada ainda."))
    r <- av$cenarios$principal
    htmltools::tagList(
      ui_veredito(av),
      ui_indicadores(r),
      ui_selecionadas(r),
      ui_calculo(r),
      ui_periodo(r, banco$anos),
      bslib::card(class = "mt-3",
        bslib::card_header(shiny::icon("book-open"), "Todas as publicações do currículo"),
        htmltools::tags$p(class = "texto-suave pequeno",
          "A situação explica por que cada publicação foi ou não considerada. As selecionadas aparecem primeiro."),
        DT::DTOutput("tabela_publicacoes", fill = FALSE)),
      ui_alertas(r)
    )
  })

  output$tabela_publicacoes <- DT::renderDT({
    shiny::req(estado$resultado)
    tabela_publicacoes_dt(estado$resultado$cenarios$principal)
  })

  output$baixar_relatorio <- shiny::downloadHandler(
    filename = function() sprintf("avaliacao_credenciamento_%s.html", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      shiny::req(estado$resultado)
      writeLines(enc2utf8(gerar_relatorio_html(estado$resultado, banco)), file, useBytes = TRUE)
    },
    contentType = "text/html; charset=utf-8"
  )

  # --------------------------------------------------- consulta periódico
  termo_busca <- shiny::debounce(shiny::reactive(input$busca_periodico), 450)
  busca <- shiny::reactive({
    input$buscar_periodico
    t <- termo_busca()
    if (is.null(t) || nchar(trimws(t)) < 3) return(data.frame())
    buscar_periodicos(con, t)
  })

  output$tabela_busca <- DT::renderDT({
    b <- busca()
    if (!nrow(b)) return(NULL)
    d <- data.frame(`Periódico` = b$titulo, Tipo = b$tipo, Editora = b$editora, `País` = b$pais, check.names = FALSE)
    DT::datatable(d, rownames = FALSE, selection = list(mode = "single", selected = 1),
                  style = "default", class = "display compact hover stripe", fillContainer = FALSE,
                  options = dt_opcoes_pt(pageLength = 5, dom = "tp",
                    language = list(info = "_START_ a _END_ de _TOTAL_ periódicos")))
  })

  output$detalhe_periodico <- shiny::renderUI({
    b <- busca()
    sel <- input$tabela_busca_rows_selected
    if (!nrow(b)) {
      t <- termo_busca()
      if (!is.null(t) && nchar(trimws(t)) >= 3)
        return(htmltools::tags$div(class = "vazio mt-3", "Nenhum periódico encontrado para esta busca."))
      return(NULL)
    }
    if (is.null(sel) || sel > nrow(b)) sel <- 1
    det <- detalhes_periodico(con, b$periodico_id[sel])
    ui_detalhe_periodico(det, cfg)
  })

  output$tabela_ranking_periodico <- DT::renderDT({
    b <- busca(); shiny::req(nrow(b) > 0)
    sel <- input$tabela_busca_rows_selected
    if (is.null(sel) || sel > nrow(b)) sel <- 1
    det <- detalhes_periodico(con, b$periodico_id[sel])
    rk <- det$ranking
    d <- data.frame(Ano = rk$ano, `Área` = rk$area,
                    `Posição` = ifelse(is.na(rk$posicao), "sem SJR", rk$posicao),
                    `Periódicos ranqueados` = rk$n_ranqueados, check.names = FALSE)
    DT::datatable(d, rownames = FALSE, selection = "none",
                  style = "default", class = "display compact hover stripe", fillContainer = FALSE,
                  options = dt_opcoes_pt(pageLength = 10, dom = "tp", order = list(list(0, "desc"), list(2, "asc")),
                    language = list(info = "_START_ a _END_ de _TOTAL_ classificações")))
  })

  # -------------------------------------------------- regras/metodologia
  output$regras_ui <- shiny::renderUI(ui_regras(cfg, banco))
}

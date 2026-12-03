# =============================================================================
# ui_telas.R — Telas (estrutura estática) de cada etapa e das demais abas
# =============================================================================

tela_inicio <- function() {
  tags <- htmltools::tags
  passo <- function(icone, titulo, texto) {
    tags$div(class = "col-12 col-sm-6 col-lg-3 mb-3",
      tags$div(class = "passo-card", tags$div(class = "icone", shiny::icon(icone)),
               tags$h5(titulo), tags$p(texto)))
  }
  tags$div(
    tags$div(class = "hero",
      tags$img(src = "logo-unicamp.png", class = "logo-hero d-none d-lg-block", alt = "Logotipo da Unicamp"),
      tags$div(class = "sobretitulo", "Unicamp · Programa de Pós-Graduação em Engenharia"),
      tags$h1("Sistema de Credenciamento Docente"),
      tags$p(class = "lead",
        "Verifique, em poucos minutos, se um pesquisador atende aos critérios de produção científica ",
        "exigidos para o credenciamento no PPGE. O sistema lê o currículo Lattes, considera licenças e ",
        "condições especiais e mostra como cada ponto foi calculado."),
      tags$div(class = "d-flex gap-2 flex-wrap mt-3",
        shiny::actionButton("iniciar", "Iniciar avaliação", icon = shiny::icon("arrow-right"),
                            class = "btn-light btn-lg"),
        shiny::actionButton("usar_exemplo_inicio", "Experimentar com um currículo de exemplo",
                            icon = shiny::icon("flask"), class = "btn-outline-light btn-lg")),
      tags$div(class = "formula",
        shiny::icon("calculator"), htmltools::HTML(
          " Critério: soma das 4 maiores notas SJR p<sub>i</sub> com p<sub>i</sub> ≥ 0,25 deve ser ≥ 1,25"))
    ),
    tags$h3(class = "mt-4 mb-3", "Como funciona"),
    tags$div(class = "row",
      passo("file-arrow-up", "1. Envie o currículo",
            "Exporte o currículo Lattes em XML e envie o arquivo (.xml ou o .zip gerado pelo Lattes)."),
      passo("calendar-plus", "2. Informe licenças",
            "Cada licença-parentalidade ou condição PcD acrescenta 2 anos; a licença médica acrescenta sua duração."),
      passo("ranking-star", "3. Seleção automática",
            "Cada artigo recebe a maior nota SJR da revista no período, e os 4 de maior nota são escolhidos."),
      passo("clipboard-check", "4. Resultado explicado",
            "Veja a pontuação de cada artigo, a soma final e baixe um relatório da avaliação.")
    ),
    shiny::uiOutput("faixa_info_inicio")
  )
}

tela_curriculo <- function() {
  tags <- htmltools::tags
  tags$div(
    bslib::layout_columns(col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(shiny::icon("file-arrow-up"), "Envie o currículo Lattes"),
        tags$p("Aceitamos o arquivo ", tags$b("XML"), " exportado pela Plataforma Lattes ",
               "ou o ", tags$b(".zip"), " que o Lattes baixa (contendo o curriculo.xml). Tamanho máximo: 10 MB."),
        tags$div(class = "zona-upload",
          shiny::fileInput("arquivo_lattes", NULL, accept = c(".xml", ".zip", "application/xml", "text/xml", "application/zip"),
                           buttonLabel = "Escolher arquivo…", placeholder = "Nenhum arquivo selecionado", width = "100%")),
        tags$div(class = "d-flex gap-2 flex-wrap align-items-center",
          tags$span(class = "texto-suave pequeno", "Sem um currículo em mãos?"),
          shiny::actionLink("usar_exemplo_1", "Usar exemplo que atende"),
          tags$span(class = "texto-suave", "·"),
          shiny::actionLink("usar_exemplo_2", "Usar exemplo com licença")),
        shiny::uiOutput("msg_upload")
      ),
      bslib::card(
        bslib::card_header(shiny::icon("circle-info"), "Como exportar o XML do Lattes"),
        tags$ol(class = "lista-passos",
          tags$li("Acesse ", tags$b("lattes.cnpq.br"), " e clique em ", tags$b("Atualizar currículo"), " (login gov.br)."),
          tags$li("Na tela do currículo, clique no ícone ", tags$b("Exportar"), "."),
          tags$li("Escolha a opção ", tags$b("XML"), " e confirme."),
          tags$li("Envie aqui o arquivo .zip baixado — não é preciso descompactar.")),
        tags$div(class = "nota-info mt-2", shiny::icon("lock"),
          " O arquivo é lido apenas em memória e apagado do servidor logo após a leitura. ",
          "Nenhum dado do currículo é gravado em banco de dados."),
        tags$p(class = "texto-suave pequeno mt-2 mb-0",
          "Por que não PDF? O PDF do Lattes é um texto diagramado, sem campos estruturados de ISSN, ",
          "ano e periódico; sua leitura seria sujeita a erros.")
      )
    ),
    shiny::uiOutput("resumo_curriculo"),
    tags$div(class = "barra-acoes",
      shiny::actionButton("voltar_inicio", "Voltar", icon = shiny::icon("arrow-left"), class = "btn-outline-secondary"),
      shiny::uiOutput("botao_ir_licencas", inline = TRUE))
  )
}

tela_licencas <- function() {
  tags <- htmltools::tags
  tags$div(
    bslib::layout_columns(col_widths = c(5, 7),
      tags$div(
        bslib::card(
          bslib::card_header(shiny::icon("calendar-plus"), "Data da solicitação"),
          input_data("data_solicitacao", NULL, valor = Sys.Date(), max = Sys.Date() + 366),
          tags$p(class = "texto-suave pequeno mb-0",
            "Período-base: os quatro anos civis completos anteriores ao ano da solicitação (ex.: qualquer data de 2026 → 2022 a 2025).")
        ),
        bslib::card(
          bslib::card_header(shiny::icon("plus"), "Adicionar licença ou condição"),
          shiny::selectInput("tipo_ocorrencia", "Tipo", choices = TIPOS_OCORRENCIA, width = "100%", selectize = FALSE),
          shiny::conditionalPanel("input.tipo_ocorrencia.indexOf('pcd') === 0",
            tags$p(class = "texto-suave pequeno",
              "Condição contínua: as datas são opcionais. Informe-as apenas se a condição tiver começado ",
              "ou terminado em data conhecida."),
            shiny::checkboxInput("pcd_informar_datas", "Informar datas", value = FALSE)),
          shiny::conditionalPanel(
            "input.tipo_ocorrencia.indexOf('pcd') !== 0 || input.pcd_informar_datas",
            bslib::layout_columns(col_widths = c(6, 6),
              input_data("oc_inicio", "Início"),
              input_data("oc_fim", "Término"))),
          shiny::actionButton("adicionar_ocorrencia", "Adicionar", icon = shiny::icon("plus"),
                              class = "btn-primary w-100"),
          shiny::uiOutput("msg_ocorrencia")
        )
      ),
      tags$div(
        bslib::card(
          bslib::card_header(shiny::icon("list-check"), "Ocorrências informadas"),
          shiny::uiOutput("lista_ocorrencias")
        ),
        bslib::card(class = "previa-periodo",
          bslib::card_header(shiny::icon("chart-line"), "Prévia do período de avaliação"),
          shiny::uiOutput("previa_periodo")
        )
      )
    ),
    tags$div(class = "barra-acoes",
      shiny::actionButton("voltar_curriculo", "Voltar", icon = shiny::icon("arrow-left"), class = "btn-outline-secondary"),
      shiny::actionButton("calcular", "Calcular resultado", icon = shiny::icon("calculator"), class = "btn-primary btn-lg"))
  )
}

tela_resultado <- function() {
  htmltools::tags$div(
    shiny::uiOutput("resultado_ui"),
    htmltools::tags$div(class = "barra-acoes",
      htmltools::tags$div(class = "d-flex gap-2 flex-wrap",
        shiny::actionButton("voltar_licencas", "Ajustar licenças", icon = shiny::icon("arrow-left"),
                            class = "btn-outline-secondary"),
        shiny::actionButton("nova_avaliacao", "Nova avaliação", icon = shiny::icon("rotate-left"),
                            class = "btn-outline-secondary")),
      shiny::downloadButton("baixar_relatorio", "Baixar relatório", class = "btn-primary btn-lg",
                            icon = shiny::icon("download")))
  )
}

aba_consulta <- function() {
  tags <- htmltools::tags
  tags$div(class = "conteudo",
    tags$h2("Consultar periódico"),
    tags$p(class = "texto-suave",
      "Pesquise um periódico pelo ISSN ou por parte do nome para ver sua nota SJR em cada ano ",
      "da base e sua posição nos rankings de área."),
    bslib::card(
      bslib::layout_columns(col_widths = c(9, 3),
        shiny::textInput("busca_periodico", NULL, placeholder = "Ex.: 0306-2619 ou Applied Energy", width = "100%"),
        shiny::actionButton("buscar_periodico", "Buscar", icon = shiny::icon("magnifying-glass"),
                            class = "btn-primary w-100")),
      DT::DTOutput("tabela_busca", fill = FALSE)
    ),
    shiny::uiOutput("detalhe_periodico")
  )
}

aba_regras <- function() {
  shiny::uiOutput("regras_ui")
}

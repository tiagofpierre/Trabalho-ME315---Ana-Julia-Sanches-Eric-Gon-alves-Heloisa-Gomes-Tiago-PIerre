# =============================================================================
# ui_componentes.R — Tema visual e componentes reutilizáveis da interface
# =============================================================================

# Paleta: fundo cinza, blocos em azul #235f77, detalhes e títulos em vinho #780002
tema_ppge <- function() {
  bslib::bs_theme(
    version = 5,
    bg = "#FFFFFF", fg = "#1F2328",
    primary = "#235F77", secondary = "#5C6670", success = "#1E7B53",
    danger = "#780002", warning = "#9A6412", info = "#235F77",
    base_font = bslib::font_collection(
      bslib::font_link("Inter", "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap"),
      "system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
    heading_font = bslib::font_collection(
      bslib::font_link("Source Serif 4", "https://fonts.googleapis.com/css2?family=Source+Serif+4:opsz,wght@8..60,600;8..60,700&display=swap"),
      "Georgia", "Times New Roman", "serif"),
    "border-radius" = "0.6rem",
    "btn-border-radius" = "0.6rem",
    "navbar-bg" = "#FFFFFF",
    "link-color" = "#780002"
  )
}

#' Marca no cabeçalho: símbolo oficial da Unicamp (arquivo fornecido pelo grupo)
marca_ppge <- function() {
  htmltools::tags$span(
    htmltools::tags$img(src = "simbolo-unicamp.png", class = "simbolo", alt = "Símbolo da Unicamp"),
    htmltools::tags$span(class = "marca-titulo", "Credenciamento Docente"),
    htmltools::tags$span(class = "marca-sub d-none d-md-inline", "PPGE · Unicamp"))
}

ETAPAS <- list(
  list(id = "inicio",    rotulo = "Início",    sub = "Apresentação"),
  list(id = "curriculo", rotulo = "Currículo", sub = "XML do Lattes"),
  list(id = "licencas",  rotulo = "Licenças",  sub = "Período de análise"),
  list(id = "resultado", rotulo = "Resultado", sub = "Avaliação")
)

#' Indicador de etapas. Etapas concluídas são clicáveis.
stepper_ui <- function(atual, maxima) {
  ids <- vapply(ETAPAS, `[[`, "", "id")
  ia <- match(atual, ids); im <- match(maxima, ids)
  htmltools::tags$ol(class = "stepper", role = "list", lapply(seq_along(ETAPAS), function(i) {
    e <- ETAPAS[[i]]
    cls <- if (i == ia) "ativo" else if (i <= im) "feito" else ""
    onclick <- if (i <= im && i != ia)
      sprintf("Shiny.setInputValue('ir_etapa', '%s', {priority: 'event'})", e$id) else NULL
    htmltools::tags$li(class = cls, onclick = onclick,
      `aria-current` = if (i == ia) "step" else NULL,
      htmltools::tags$span(class = "num", if (i < ia || (i <= im && i != ia)) shiny::icon("check") else i),
      htmltools::tags$span(class = "rotulo", e$rotulo, htmltools::tags$span(class = "rotulo-sub", e$sub)))
  }))
}

classe_status <- function(status, selecionada = FALSE) {
  if (isTRUE(selecionada)) return("st-sel")
  switch(status,
    "Elegível" = "st-eleg",
    "Fora do período" = "st-fora",
    "Duplicada no currículo" = "st-fora",
    "Aceito, ainda não publicado" = "st-fora",
    "Natureza não considerada" = "st-fora",
    "Periódico não encontrado no SJR" = "st-erro",
    "st-alerta")
}

badge_status <- function(status, selecionada = FALSE) {
  rot <- if (isTRUE(selecionada)) "Selecionada" else status
  sprintf('<span class="badge-status %s">%s</span>', classe_status(status, selecionada),
          htmltools::htmlEscape(rot))
}

iniciais <- function(nome) {
  p <- strsplit(trimws(nome), "\\s+")[[1]]
  p <- p[!tolower(p) %in% c("de", "da", "do", "das", "dos", "e")]
  if (!length(p)) return("?")
  toupper(paste0(substr(p[1], 1, 1), if (length(p) > 1) substr(p[length(p)], 1, 1) else ""))
}

icone_tipo <- function(tipo) {
  switch(categoria_tipo(tipo),
    parentalidade = shiny::icon("baby"),
    medica = shiny::icon("notes-medical"),
    pcd = shiny::icon("universal-access"),
    shiny::icon("circle-info"))
}

fmt <- function(x, d = 4) ifelse(is.na(x), "—", formatar_numero(truncar(x, d), d))

#' Opções padrão das tabelas DT em português (sem depender de CDN).
dt_opcoes_pt <- function(...) {
  utils::modifyList(list(
    language = list(
      search = "Buscar:", lengthMenu = "Mostrar _MENU_ linhas",
      info = "_START_ a _END_ de _TOTAL_ publicações", infoEmpty = "Nenhuma publicação",
      infoFiltered = "(filtrado de _MAX_)", zeroRecords = "Nenhum registro encontrado",
      emptyTable = "Nenhum dado disponível",
      paginate = list(first = "Primeira", last = "Última", `next` = "Próxima", previous = "Anterior")),
    pageLength = 10, autoWidth = FALSE, dom = "ftip", scrollX = TRUE
  ), list(...))
}

#' Campo de data nativo do navegador (<input type="date">). Funciona sem
#' bibliotecas JavaScript externas, usa o calendário do próprio dispositivo e
#' exibe a data no formato local (dd/mm/aaaa em navegadores em português).
input_data <- function(id, rotulo, valor = NULL, min = NULL, max = NULL) {
  htmltools::tags$div(class = "form-group shiny-input-container w-100",
    if (!is.null(rotulo)) htmltools::tags$label(class = "control-label form-label", `for` = id, rotulo),
    htmltools::tags$input(id = id, type = "date", class = "form-control input-data-nativa",
      value = if (is.null(valor) || is.na(valor)) "" else format(as.Date(valor), "%Y-%m-%d"),
      min = if (!is.null(min)) format(as.Date(min), "%Y-%m-%d"),
      max = if (!is.null(max)) format(as.Date(max), "%Y-%m-%d")))
}

#' Converte o valor de input_data() em Date (NA se vazio ou inválido).
ler_data <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[1]) || !nzchar(x[1])) return(as.Date(NA))
  d <- tryCatch(as.Date(x[1], format = "%Y-%m-%d"), error = function(e) as.Date(NA))
  if (!is.na(d) && (d < as.Date("1950-01-01") || d > as.Date("2100-12-31"))) return(as.Date(NA))
  d
}

atualizar_data <- function(session, id, valor = NULL) {
  session$sendInputMessage(id, list(value = if (is.null(valor) || is.na(valor)) "" else format(as.Date(valor), "%Y-%m-%d")))
}

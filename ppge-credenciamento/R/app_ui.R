# =============================================================================
# app_ui.R — Interface principal
# =============================================================================

JS_APP <- "
(function() {
  var b = new Shiny.InputBinding();
  $.extend(b, {
    find: function(scope) { return $(scope).find('input.input-data-nativa'); },
    getValue: function(el) { return el.value ? el.value : null; },
    setValue: function(el, v) { el.value = v || ''; },
    subscribe: function(el, cb) { $(el).on('change.ppgeData', function() { cb(false); }); },
    unsubscribe: function(el) { $(el).off('.ppgeData'); },
    receiveMessage: function(el, data) {
      if (data.hasOwnProperty('value')) { el.value = data.value || ''; $(el).trigger('change'); }
    }
  });
  Shiny.inputBindings.register(b, 'ppge.dataNativa');
})();
$(document).on('shiny:connected', function() {
  Shiny.addCustomMessageHandler('rolar_topo', function(x) { window.scrollTo({top: 0, behavior: 'smooth'}); });
  Shiny.addCustomMessageHandler('limpar_upload', function(x) {
    var el = $('#arquivo_lattes');
    el.val('');
    el.closest('.input-group').find('input[type=text]').val('');
    $('#arquivo_lattes_progress').css('visibility', 'hidden');
  });
});
$(document).on('keydown', '#busca_periodico', function(e) {
  if (e.key === 'Enter') { $('#buscar_periodico').click(); }
});
"

app_ui <- function(request) {
  tags <- htmltools::tags
  bslib::page_navbar(
    id = "nav",
    title = marca_ppge(),
    window_title = "Credenciamento Docente PPGE",
    theme = tema_ppge(),
    bg = "#FFFFFF",
    inverse = FALSE,
    fillable = FALSE,
    lang = "pt-BR",
    header = tags$head(
      tags$link(rel = "stylesheet", href = "estilo.css"),
      tags$link(rel = "icon", type = "image/png", href = "favicon.png"),
      tags$meta(name = "description", content = "Avaliação automática dos critérios de credenciamento docente do PPGE a partir do currículo Lattes e do ranking SJR."),
      tags$script(htmltools::HTML(JS_APP))
    ),
    bslib::nav_panel("Avaliação", icon = shiny::icon("clipboard-check"), value = "avaliacao",
      tags$div(class = "conteudo",
        shiny::uiOutput("stepper"),
        bslib::navset_hidden(id = "etapas",
          bslib::nav_panel_hidden("inicio", tela_inicio()),
          bslib::nav_panel_hidden("curriculo", tela_curriculo()),
          bslib::nav_panel_hidden("licencas", tela_licencas()),
          bslib::nav_panel_hidden("resultado", tela_resultado())
        )
      )
    ),
    bslib::nav_panel("Consultar periódico", icon = shiny::icon("magnifying-glass"), value = "consulta",
                     aba_consulta()),
    bslib::nav_panel("Regras e metodologia", icon = shiny::icon("book-open"), value = "regras",
                     aba_regras()),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::uiOutput("selo_base", inline = TRUE)),
    footer = tags$div(class = "rodape",
      shiny::icon("shield-halved"),
      " Os currículos enviados são processados apenas em memória e descartados após a leitura; ",
      "nenhum dado pessoal é armazenado. Dados de periódicos: SCImago Journal Rank (SJR).")
  )
}

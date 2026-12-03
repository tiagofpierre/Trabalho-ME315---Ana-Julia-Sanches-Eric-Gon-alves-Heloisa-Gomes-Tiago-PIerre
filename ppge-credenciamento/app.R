# =============================================================================
# Sistema de Credenciamento Docente — PPGE
# Ponto de entrada da aplicação Shiny.
#
#   shiny::runApp()          # na raiz do projeto
#
# Os arquivos da pasta R/ são carregados automaticamente pelo Shiny.
# O banco data/sjr.sqlite deve existir (Rscript scripts/construir_banco.R).
# =============================================================================

library(shiny)

options(
  shiny.maxRequestSize = 10 * 1024^2,   # limite de upload: 10 MB
  shiny.sanitize.errors = TRUE,         # não expõe mensagens internas ao usuário
  shiny.usecairo = FALSE
)

shiny::onStop(function() liberar_recursos())

shinyApp(ui = app_ui, server = app_server)

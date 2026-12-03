# Instala os pacotes necessários para executar, testar e publicar a aplicação.
# Uso: source("scripts/instalar_pacotes.R")
pacotes <- c(
  "shiny",     # interface web
  "bslib",     # tema e componentes (Bootstrap 5)
  "DT",        # tabelas interativas
  "DBI",       # interface de banco de dados
  "RSQLite",   # SQLite
  "xml2",      # leitura do XML do Lattes
  "jsonlite",  # parâmetros de lista nas consultas SQL
  "htmltools", # geração de HTML (relatório)
  "testthat",  # testes automatizados
  "rsconnect"  # publicação no shinyapps.io / Posit Connect Cloud
)
faltando <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltando)) {
  message("Instalando: ", paste(faltando, collapse = ", "))
  install.packages(faltando)
} else {
  message("Todos os pacotes já estão instalados.")
}
# Versões mínimas testadas: R 4.3, shiny 1.8, bslib 0.6, DT 0.31, RSQLite 2.3, xml2 1.3

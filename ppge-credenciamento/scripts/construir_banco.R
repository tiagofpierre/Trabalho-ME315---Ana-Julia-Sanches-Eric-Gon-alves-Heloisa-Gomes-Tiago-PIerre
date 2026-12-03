#!/usr/bin/env Rscript
# =============================================================================
# Cria data/sjr.sqlite a partir dos arquivos do Scimago em data-raw/sjr/
#
# Uso (na raiz do projeto):
#   Rscript scripts/construir_banco.R
#   Rscript scripts/construir_banco.R <pasta_csv> <arquivo_saida.sqlite>
# =============================================================================

if (!isTRUE(l10n_info()$`UTF-8`)) invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "C.UTF-8")))
args <- commandArgs(trailingOnly = TRUE)
dir_csv <- if (length(args) >= 1) args[1] else file.path("data-raw", "sjr")
destino <- if (length(args) >= 2) args[2] else file.path("data", "sjr.sqlite")

for (p in c("DBI", "RSQLite")) {
  if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p, ": install.packages('", p, "')")
}
source(file.path("R", "utils.R"), encoding = "UTF-8")
source(file.path("R", "importacao_sjr.R"), encoding = "UTF-8")

resumo <- construir_banco(dir_csv, destino)
cat("\nResumo da importação\n")
cat("  Arquivos lidos ......:", resumo$arquivos, "\n")
cat("  Áreas ...............:", resumo$areas, "\n")
cat("  Anos ................:", paste(resumo$anos, collapse = ", "), "\n")
cat("  Periódicos ..........:", resumo$periodicos, "\n")
cat("  ISSNs ...............:", resumo$issns, "\n")
cat("  Linhas de ranking ...:", resumo$linhas_ranking, "\n")
cat("  Inconsistências .....:", resumo$inconsistencias, "(tabela inconsistencia_importacao)\n")
cat("  Tamanho do banco ....:", round(file.size(destino) / 1024^2, 1), "MB\n")

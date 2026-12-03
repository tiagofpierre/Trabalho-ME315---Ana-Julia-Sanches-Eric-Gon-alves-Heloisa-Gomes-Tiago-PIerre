#!/usr/bin/env Rscript
# =============================================================================
# Incorpora um novo lote de arquivos do Scimago (CSV) a data-raw/sjr/ sem
# duplicar nem sobrescrever dados existentes, e registra a origem no
# data-raw/sjr/MANIFESTO.csv.
#
# Uso (na raiz do projeto):
#   Rscript scripts/incorporar_lote_sjr.R <pasta_do_lote> "<origem>" [AAAA-MM-DD]
# Exemplo:
#   Rscript scripts/incorporar_lote_sjr.R ~/Downloads/lote3 "ZIP enviado pelo professor" 2027-03-10
#
# Depois, reconstrua o banco:  Rscript scripts/construir_banco.R
# =============================================================================
if (!isTRUE(l10n_info()$`UTF-8`)) invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "C.UTF-8")))
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) stop("Uso: Rscript scripts/incorporar_lote_sjr.R <pasta_do_lote> \"<origem>\" [AAAA-MM-DD]")
source(file.path("R", "utils.R"), encoding = "UTF-8")
source(file.path("R", "importacao_sjr.R"), encoding = "UTF-8")
recebido <- if (length(args) >= 3) as.Date(args[3]) else Sys.Date()
dec <- incorporar_lote_sjr(args[1], file.path("data-raw", "sjr"), origem = args[2], recebido_em = recebido)
print(table(dec$situacao))
if (length(attr(dec, "fora_padrao"))) cat("Ignorados (nome fora do padrão):", attr(dec, "fora_padrao"), sep = "\n  ")
cat("\nPróximo passo: Rscript scripts/construir_banco.R\n")

#!/usr/bin/env Rscript
# =============================================================================
# Registro da análise que embasou a decisão sobre a "nota" p_i da revista.
# Compara (a) o percentil na área, calculado a partir da posição (Rank), com
# (b) o valor da coluna SJR. DECISÃO DO PROFESSOR (02/12/2026): vale (b), o
# maior valor SJR entre os anos do período. O sistema usa (b).
# Gera docs/ANALISE_SJR_PERCENTIL.md. Uso: Rscript scripts/comparar_metricas.R
# =============================================================================
if (!isTRUE(l10n_info()$`UTF-8`)) invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "C.UTF-8")))
invisible(lapply(list.files("R", full.names = TRUE, pattern = "\\.R$"), source, encoding = "UTF-8"))
con <- conectar_banco()
f2 <- function(x, d = 3) formatC(x, format = "f", digits = d, decimal.mark = ",")
pc <- function(x) paste0(formatC(100 * x, format = "f", digits = 1, decimal.mark = ","), "%")
out <- character()
add <- function(...) out <<- c(out, paste0(...))

# 1. Escala da coluna SJR ------------------------------------------------------
pa <- DBI::dbGetQuery(con, "SELECT ano, sjr FROM periodico_ano WHERE sjr IS NOT NULL")
add("# Análise: valor SJR × percentil na área\n")
add("Gerado por `scripts/comparar_metricas.R` em ", format(Sys.Date(), "%d/%m/%Y"), " a partir de `data/sjr.sqlite`.\n")
add("> **Decisão do professor (02/12/2026):** a nota da revista é o **valor da coluna SJR**, e vale o maior valor entre os anos ",
    "do período de análise (max{X1, …, Xn}). O sistema usa essa regra desde a versão 1.2. Esta análise fica como registro de ",
    "como as duas leituras se comparam e do impacto da decisão.\n")
add("## 1. Escala da coluna SJR\n")
add("| Ano | Periódicos com SJR | Mínimo | 1º quartil | Mediana | 3º quartil | Máximo | SJR ≥ 0,25 | SJR ≥ 1,25 |")
add("|---|---|---|---|---|---|---|---|---|")
for (a in sort(unique(pa$ano))) {
  x <- pa$sjr[pa$ano == a]; q <- stats::quantile(x, c(.25, .5, .75), type = 1)
  add(sprintf("| %d | %s | %s | %s | %s | %s | %s | %s | %s |", a, format(length(x), big.mark = "."), f2(min(x)),
              f2(q[1]), f2(q[2]), f2(q[3]), f2(max(x)), pc(mean(x >= 0.25)), pc(mean(x >= 1.25))))
}
add("\nO valor SJR é um indicador de prestígio por documento, **sem limite superior** e com piso de 0,100 nos arquivos. ",
    "O percentil é uma posição relativa entre 0 e 1 dentro de cada área.\n")

# 2. Periódicos elegíveis no período 2022–2025 --------------------------------
anos <- 2022:2025
rk <- DBI::dbGetQuery(con, sprintf("
  SELECT r.periodico_id, r.ano, r.posicao, aa.n_ranqueados, pa.sjr, p.tipo
    FROM ranking_area r JOIN area_ano aa ON aa.area_id = r.area_id AND aa.ano = r.ano
    JOIN periodico_ano pa ON pa.periodico_id = r.periodico_id AND pa.ano = r.ano
    JOIN periodico p ON p.periodico_id = r.periodico_id
   WHERE r.posicao IS NOT NULL AND r.ano BETWEEN %d AND %d AND p.tipo IN ('journal', 'trade journal')", min(anos), max(anos)))
rk$pct <- (rk$n_ranqueados - rk$posicao + 1) / rk$n_ranqueados
por <- do.call(rbind, lapply(split(rk, rk$periodico_id), function(d)
  data.frame(periodico_id = d$periodico_id[1], pct = max(d$pct), sjr = max(d$sjr))))
tab <- table(percentil = ifelse(por$pct >= 0.25, "pct ≥ 0,25", "pct < 0,25"),
             sjr = ifelse(por$sjr >= 0.25, "SJR ≥ 0,25", "SJR < 0,25"))
add("## 2. Quem pontua em cada definição (periódicos elegíveis, período-base 2022–2025)\n")
add("Para cada periódico do tipo *journal* ou *trade journal*: maior percentil (entre áreas e anos) e maior valor SJR (entre anos).\n")
add("| | SJR ≥ 0,25 | SJR < 0,25 | Total |")
add("|---|---|---|---|")
for (lin in rownames(tab)) add(sprintf("| **%s** | %s | %s | %s |", lin, format(tab[lin, "SJR ≥ 0,25"], big.mark = "."),
                                       format(tab[lin, "SJR < 0,25"], big.mark = "."), format(sum(tab[lin, ]), big.mark = ".")))
add(sprintf("\n- Pontuam pelo percentil: **%s** dos %s periódicos; pelo valor SJR: **%s**.",
            pc(mean(por$pct >= 0.25)), format(nrow(por), big.mark = "."), pc(mean(por$sjr >= 0.25))))
add(sprintf("- %s periódicos pontuam pelo percentil e **deixam de pontuar** pelo valor SJR; %s fazem o inverso.",
            format(tab["pct ≥ 0,25", "SJR < 0,25"], big.mark = "."), format(tab["pct < 0,25", "SJR ≥ 0,25"], big.mark = ".")))
add(sprintf("- Um único artigo em periódico com SJR ≥ 1,25 já atinge sozinho a soma mínima pelo valor SJR (%s dos periódicos elegíveis); pelo percentil, nenhum artigo isolado chega a 1,25 (máximo 1,0).",
            pc(mean(por$sjr >= 1.25))))
add(sprintf("- Correlação de Spearman entre maior percentil e maior SJR: %s (as duas medidas andam juntas, mas em escalas diferentes).\n",
            f2(stats::cor(por$pct, por$sjr, method = "spearman"), 2)))

# 3. Exemplos de periódicos -----------------------------------------------------
ex <- c("Applied Energy", "Journal of Cleaner Production", "Journal of Applied Statistics", "Materials Research",
        "Brazilian Journal of Chemical Engineering", "Pesquisa Operacional", "Gestao e Producao",
        "REM - International Engineering Journal", "Engenharia Sanitaria e Ambiental", "Revista Escola de Minas")
pid <- DBI::dbGetQuery(con, "SELECT periodico_id, titulo FROM periodico WHERE titulo IN (SELECT value FROM json_each(?))",
                       params = list(json_param(ex)))
add("## 3. Exemplos (período 2022–2025)\n")
add("| Periódico | Maior percentil | Pontua? | Maior SJR | Pontua? |")
add("|---|---|---|---|---|")
for (i in seq_len(nrow(pid))) {
  r <- por[por$periodico_id == pid$periodico_id[i], ]
  if (!nrow(r)) next
  add(sprintf("| %s | %s | %s | %s | %s |", pid$titulo[i], f2(r$pct, 4), if (r$pct >= 0.25) "sim" else "não",
              f2(r$sjr), if (r$sjr >= 0.25) "sim" else "não"))
}

dir.create("docs", showWarnings = FALSE)
writeLines(out, file.path("docs", "ANALISE_SJR_PERCENTIL.md"), useBytes = TRUE)
cat(out, sep = "\n")

# =============================================================================
# db.R — Acesso ao banco SQLite (somente leitura, consultas parametrizadas)
# -----------------------------------------------------------------------------
# A aplicação abre o banco em modo SOMENTE LEITURA: nenhum dado de usuário é
# gravado e nenhuma consulta consegue alterar as tabelas. Todas as consultas
# usam parâmetros (?) — listas de valores são enviadas como um único parâmetro
# JSON e expandidas com json_each(), sem concatenação de texto em SQL.
# =============================================================================

#' Pasta raiz da aplicação (permite rodar testes a partir de outra pasta).
caminho_app <- function(...) file.path(Sys.getenv("PPGE_APP_DIR", "."), ...)

caminho_banco_padrao <- function() {
  Sys.getenv("PPGE_DB_PATH", caminho_app("data", "sjr.sqlite"))
}

conectar_banco <- function(caminho = caminho_banco_padrao()) {
  if (!file.exists(caminho)) {
    stop("Banco de dados não encontrado em '", caminho,
         "'. Execute: Rscript scripts/construir_banco.R")
  }
  DBI::dbConnect(RSQLite::SQLite(), caminho, flags = RSQLite::SQLITE_RO,
                 bigint = "numeric")
}

json_param <- function(x) {
  x <- unique(x[!is.na(x)])
  as.character(jsonlite::toJSON(if (length(x)) x else character(0), auto_unbox = FALSE))
}

#' Periódicos com algum dos ISSNs informados.
consultar_por_issn <- function(con, issns) {
  DBI::dbGetQuery(con, "
    SELECT pi.issn, p.periodico_id, p.titulo, p.tipo, p.titulo_normalizado
      FROM periodico_issn pi
      JOIN periodico p ON p.periodico_id = pi.periodico_id
     WHERE pi.issn IN (SELECT value FROM json_each(?))",
    params = list(json_param(issns)))
}

#' Periódicos cujo título normalizado é exatamente um dos informados.
consultar_por_titulo <- function(con, titulos_norm) {
  DBI::dbGetQuery(con, "
    SELECT periodico_id, titulo, tipo, titulo_normalizado
      FROM periodico
     WHERE titulo_normalizado IN (SELECT value FROM json_each(?))",
    params = list(json_param(titulos_norm)))
}

#' Posições ranqueadas dos periódicos nos anos informados (todas as áreas).
consultar_rankings <- function(con, periodico_ids, anos) {
  DBI::dbGetQuery(con, "
    SELECT r.periodico_id, r.ano, a.nome AS area, r.posicao, aa.n_ranqueados, aa.n_total,
           pa.sjr, pa.melhor_quartil
      FROM ranking_area r
      JOIN area_ano aa      ON aa.area_id = r.area_id AND aa.ano = r.ano
      JOIN area a           ON a.area_id = r.area_id
      JOIN periodico_ano pa ON pa.periodico_id = r.periodico_id AND pa.ano = r.ano
     WHERE r.posicao IS NOT NULL
       AND r.periodico_id IN (SELECT value FROM json_each(?))
       AND r.ano          IN (SELECT value FROM json_each(?))",
    params = list(json_param(periodico_ids), json_param(as.integer(anos))))
}

#' Valores SJR (nota da revista) dos periódicos nos anos informados.
#' Só anos em que o periódico tem SJR (está ranqueado).
consultar_sjr <- function(con, periodico_ids, anos) {
  DBI::dbGetQuery(con, "
    SELECT periodico_id, ano, sjr, melhor_quartil
      FROM periodico_ano
     WHERE sjr IS NOT NULL
       AND periodico_id IN (SELECT value FROM json_each(?))
       AND ano          IN (SELECT value FROM json_each(?))",
    params = list(json_param(periodico_ids), json_param(as.integer(anos))))
}

anos_disponiveis <- function(con) {
  DBI::dbGetQuery(con, "SELECT DISTINCT ano FROM area_ano ORDER BY ano")$ano
}

resumo_banco <- function(con) {
  meta <- DBI::dbGetQuery(con, "SELECT chave, valor FROM metadados")
  m <- stats::setNames(meta$valor, meta$chave)
  list(
    anos = anos_disponiveis(con),
    n_areas = DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM area")$n,
    n_periodicos = DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM periodico")$n,
    n_issn = DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM periodico_issn")$n,
    n_rankings = DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM ranking_area")$n,
    construido_em = unname(m["construido_em"]),
    lotes = if ("lotes" %in% names(m)) unname(m["lotes"]) else NULL,
    areas = DBI::dbGetQuery(con, "SELECT nome FROM area ORDER BY nome")$nome
  )
}

#' Busca para a aba "Consultar periódico": ISSN exato ou parte do título.
buscar_periodicos <- function(con, termo, limite = 25L) {
  termo <- trimws(termo %||% "")
  if (!nzchar(termo)) return(data.frame())
  issn <- normalizar_issn(termo)
  if (!is.na(issn)) {
    res <- DBI::dbGetQuery(con, "
      SELECT DISTINCT p.periodico_id, p.titulo, p.tipo, p.editora, p.pais
        FROM periodico_issn pi JOIN periodico p ON p.periodico_id = pi.periodico_id
       WHERE pi.issn = ?", params = list(issn))
    if (nrow(res)) return(res)
  }
  norm <- normalizar_texto(termo)
  if (nchar(norm) < 3) return(data.frame())
  padrao <- paste0("%", gsub("([%_\\\\])", "\\\\\\1", norm), "%")
  DBI::dbGetQuery(con, "
    SELECT periodico_id, titulo, tipo, editora, pais
      FROM periodico
     WHERE titulo_normalizado LIKE ? ESCAPE '\\'
     ORDER BY CASE WHEN titulo_normalizado = ? THEN 0
                   WHEN titulo_normalizado LIKE ? ESCAPE '\\' THEN 1 ELSE 2 END,
              length(titulo)
     LIMIT ?",
    params = list(padrao, norm, paste0(substring(padrao, 2)), as.integer(limite)))
}

detalhes_periodico <- function(con, periodico_id) {
  info <- DBI::dbGetQuery(con, "SELECT * FROM periodico WHERE periodico_id = ?",
                          params = list(periodico_id))
  issn <- DBI::dbGetQuery(con, "SELECT issn FROM periodico_issn WHERE periodico_id = ?",
                          params = list(periodico_id))$issn
  anos <- DBI::dbGetQuery(con, "
    SELECT ano, sjr, melhor_quartil, h_index, categorias
      FROM periodico_ano WHERE periodico_id = ? ORDER BY ano", params = list(periodico_id))
  rank <- DBI::dbGetQuery(con, "
    SELECT r.ano, a.nome AS area, r.posicao, aa.n_ranqueados
      FROM ranking_area r
      JOIN area_ano aa ON aa.area_id = r.area_id AND aa.ano = r.ano
      JOIN area a ON a.area_id = r.area_id
     WHERE r.periodico_id = ?
     ORDER BY r.ano, a.nome", params = list(periodico_id))
  list(info = info, issn = issn, anos = anos, ranking = rank)
}

#' Carrega títulos para sugestões de correspondência (feito uma vez por processo).
carregar_titulos <- function(con) {
  DBI::dbGetQuery(con, "SELECT periodico_id, titulo, titulo_normalizado FROM periodico")
}

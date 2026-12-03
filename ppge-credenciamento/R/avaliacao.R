# =============================================================================
# avaliacao.R — Correspondência de periódicos, pontuação e resultado
# -----------------------------------------------------------------------------
# Regra [REGULAMENTO]:  sum_{i=1}^{4} p_i * I(p_i >= 0,25) >= 1,25
# [CONFIRMADO PELO PROFESSOR] p_i = valor da coluna SJR da revista; vale o MAIOR
#   valor entre todos os anos do período de análise: p_i = max{X_1, ..., X_n}.
#   O valor SJR é o mesmo em todas as áreas em que a revista aparece.
# Decisão [GRUPO]: o sistema escolhe automaticamente as 4 publicações com maior
#   nota entre as elegíveis (o docente não indica os artigos).
# Decisão [TÉCNICA]: o SJR tem 3 casas decimais; as notas são tratadas como
#   milésimos inteiros e a comparação com 0,25 e 1,25 é exata (sem erro de
#   ponto flutuante). Valores exibidos são truncados, nunca arredondados para cima.
# =============================================================================

STATUS <- list(
  elegivel     = "Elegível",
  duplicada    = "Duplicada no currículo",
  aceito       = "Aceito, ainda não publicado",
  natureza     = "Natureza não considerada",
  sem_ano      = "Ano de publicação ausente",
  fora         = "Fora do período",
  nao_achado   = "Periódico não encontrado no SJR",
  tipo         = "Fonte não é periódico",
  sem_ranking  = "Sem classificação SJR no período"
)

STOPWORDS_TITULO <- c("journal", "journals", "international", "revista", "brazilian", "brasileira",
                      "of", "and", "the", "for", "in", "on", "de", "da", "do", "das", "dos",
                      "e", "em", "research", "science", "sciences", "review", "letters", "studies")

#' Sugere o periódico mais parecido (apenas informativo — nunca pontua).
sugerir_periodico <- function(nome, cache, minimo = 0.62) {
  if (is.null(cache) || is.na(nome) || !nzchar(nome)) return(NULL)
  norm <- normalizar_texto(nome)
  tok <- setdiff(strsplit(norm, " ", fixed = TRUE)[[1]], STOPWORDS_TITULO)
  tok <- tok[nchar(tok) >= 4]
  if (length(tok) == 0) return(NULL)
  tok <- tok[order(-nchar(tok))][seq_len(min(2, length(tok)))]
  cand <- Reduce(`&`, lapply(tok, function(t) grepl(t, cache$titulo_normalizado, fixed = TRUE)))
  idx <- which(cand)
  if (length(idx) == 0) idx <- which(grepl(tok[1], cache$titulo_normalizado, fixed = TRUE))
  if (length(idx) == 0) return(NULL)
  idx <- idx[seq_len(min(300, length(idx)))]
  s <- similaridade_titulos(rep(norm, length(idx)), cache$titulo_normalizado[idx])
  j <- which.max(s)
  if (length(j) == 0 || is.na(s[j]) || s[j] < minimo) return(NULL)
  list(periodico_id = cache$periodico_id[idx[j]], titulo = cache$titulo[idx[j]], similaridade = s[j])
}

#' Etapa independente do período: duplicidades e correspondência com o SJR.
preparar_publicacoes <- function(curriculo, con, cfg = config_regras(), cache_titulos = NULL) {
  art <- curriculo$artigos
  n <- nrow(art)
  art$duplicada_de <- rep(NA_integer_, n)
  art$metodo <- rep(NA_character_, n)
  art$periodico_sjr <- rep(NA_character_, n)
  art$tipo_fonte <- rep(NA_character_, n)
  art$ids_sjr <- vector("list", n)
  art$alertas <- vector("list", n)
  if (n == 0) return(art)
  add_alerta <- function(i, txt) art$alertas[[i]] <<- c(art$alertas[[i]], txt)

  # -------------------------------------------------------- duplicidades
  chave_doi <- art$doi
  chave_tit <- paste(normalizar_texto(art$titulo), art$ano)
  for (i in seq_len(n)) {
    if (i == 1) next
    ant <- seq_len(i - 1)
    j <- if (!is.na(chave_doi[i])) ant[chave_doi[ant] %in% chave_doi[i]] else integer()
    if (!length(j) && nzchar(normalizar_texto(art$titulo[i])))
      j <- ant[chave_tit[ant] == chave_tit[i]]
    j <- j[is.na(art$duplicada_de[j])]
    if (length(j)) {
      art$duplicada_de[i] <- j[1]
      add_alerta(i, sprintf("Registro repetido no Lattes (mesmo %s da publicação nº %d); contado uma única vez.",
                            if (!is.na(chave_doi[i]) && chave_doi[i] %in% chave_doi[j[1]]) "DOI" else "título e ano", j[1]))
    }
  }

  # ------------------------------------------------- ISSN: formato e dígito
  for (i in seq_len(n)) {
    if (!is.na(art$issn_informado[i]) && is.na(art$issn[i]))
      add_alerta(i, sprintf("ISSN informado ('%s') em formato inválido.", art$issn_informado[i]))
    else if (!is.na(art$issn[i]) && !issn_valido(art$issn[i]))
      add_alerta(i, sprintf("ISSN %s tem dígito verificador inválido — possível erro de digitação no Lattes.",
                            formatar_issn(art$issn[i])))
  }

  # --------------------------------------------- correspondência por ISSN
  por_issn <- consultar_por_issn(con, art$issn)
  for (i in which(!is.na(art$issn))) {
    q <- por_issn[por_issn$issn == art$issn[i], ]
    if (nrow(q) == 0) next
    art$ids_sjr[[i]] <- unique(q$periodico_id)
    art$metodo[i] <- "ISSN"
    art$periodico_sjr[i] <- q$titulo[1]
    aceitos <- q$tipo[q$tipo %in% cfg$elegibilidade$tipos_fonte_aceitos]
    art$tipo_fonte[i] <- if (length(aceitos)) aceitos[1] else q$tipo[1]
    if (length(unique(q$periodico_id)) > 1)
      add_alerta(i, sprintf("O ISSN %s está associado a %d registros no SJR; foi considerado o maior valor SJR entre eles.",
                            formatar_issn(art$issn[i]), length(unique(q$periodico_id))))
    sim <- similaridade_titulos(art$periodico[i], q$titulo[1])
    if (!is.na(sim) && sim < cfg$elegibilidade$limiar_similaridade_titulo)
      add_alerta(i, sprintf("O nome do periódico no Lattes ('%s') difere do registrado no SJR para este ISSN ('%s'). Confira o ISSN.",
                            art$periodico[i], q$titulo[1]))
  }

  # -------------------------------------------- correspondência por título
  sem <- which(is.na(art$metodo))
  if (length(sem) && isTRUE(cfg$elegibilidade$permitir_correspondencia_por_titulo)) {
    norms <- normalizar_texto(art$periodico[sem])
    por_tit <- consultar_por_titulo(con, norms[nzchar(norms)])
    for (k in seq_along(sem)) {
      i <- sem[k]
      q <- por_tit[por_tit$titulo_normalizado == norms[k], ]
      if (nrow(q) == 1) {
        art$ids_sjr[[i]] <- q$periodico_id
        art$metodo[i] <- "Título"
        art$periodico_sjr[i] <- q$titulo
        art$tipo_fonte[i] <- q$tipo
        add_alerta(i, if (is.na(art$issn[i]))
          "Periódico identificado pelo nome, pois o ISSN não foi informado no Lattes. Confira a correspondência." else
            sprintf("O ISSN %s não consta no SJR; o periódico foi identificado pelo nome. Confira a correspondência.",
                    formatar_issn(art$issn[i])))
      } else if (nrow(q) > 1) {
        add_alerta(i, sprintf("Há %d periódicos no SJR com o nome '%s'; sem ISSN válido não é possível escolher um. Corrija o ISSN no Lattes.",
                              nrow(q), art$periodico[i]))
      }
    }
  }

  # --------------------------------------------- sugestões (não pontuam)
  for (i in which(is.na(art$metodo))) {
    s <- sugerir_periodico(art$periodico[i], cache_titulos)
    if (!is.null(s))
      add_alerta(i, sprintf("Periódico não localizado. Nome mais parecido no SJR: '%s' (não utilizado no cálculo). Verifique o ISSN no Lattes.",
                            s$titulo))
  }
  art
}

#' Etapa dependente do período: elegibilidade, notas SJR, seleção e soma.
pontuar_publicacoes <- function(prep, periodo, con, cfg = config_regras()) {
  pc <- cfg$pontuacao; el <- cfg$elegibilidade
  art <- prep
  n <- nrow(art)
  anos_db <- anos_disponiveis(con)
  anos_dados <- intersect(periodo$anos, anos_db)
  art$p_num <- rep(NA_real_, n); art$p_den <- rep(NA_real_, n)
  art$p_ano <- rep(NA_real_, n); art$p_quartil <- rep(NA_character_, n)
  art$n_anos_sjr <- rep(NA_integer_, n); art$sjr_por_ano <- rep(NA_character_, n)
  art$status <- rep(NA_character_, n)

  ids_todos <- unique(unlist(art$ids_sjr))
  notas <- if (length(ids_todos) && length(anos_dados)) consultar_sjr(con, ids_todos, anos_dados) else
    data.frame(periodico_id = numeric(), ano = integer(), sjr = numeric(), melhor_quartil = character())
  # o SJR vem com 3 casas decimais: milésimos inteiros permitem comparação exata
  notas$mil <- round(notas$sjr * 1000)

  for (i in seq_len(n)) {
    st <- if (!is.na(art$duplicada_de[i])) STATUS$duplicada
    else if (art$situacao[i] == "aceito" && !isTRUE(el$incluir_aceitos)) STATUS$aceito
    else if (is.na(art$natureza[i]) || !art$natureza[i] %in% el$naturezas_aceitas) STATUS$natureza
    else if (is.na(art$ano[i])) STATUS$sem_ano
    else if (!art$ano[i] %in% periodo$anos) STATUS$fora
    else if (length(art$ids_sjr[[i]]) == 0) STATUS$nao_achado
    else if (!art$tipo_fonte[i] %in% el$tipos_fonte_aceitos) STATUS$tipo
    else NA_character_

    if (is.na(st)) {
      r <- notas[notas$periodico_id %in% art$ids_sjr[[i]], , drop = FALSE]
      if (nrow(r) == 0) {
        st <- STATUS$sem_ranking
      } else {
        # se o ISSN levar a mais de um registro, vale o maior SJR de cada ano
        r <- r[order(r$ano, -r$mil), ]
        r <- r[!duplicated(r$ano), ]
        # p_i = max{X_1, ..., X_n}; empate: ano mais recente
        m <- r[order(-r$mil, -r$ano), ][1, ]
        art$p_num[i] <- m$mil; art$p_den[i] <- 1000
        art$p_ano[i] <- m$ano; art$p_quartil[i] <- m$melhor_quartil
        art$n_anos_sjr[i] <- nrow(r)
        art$sjr_por_ano[i] <- paste(sprintf("%d: %s", as.integer(r$ano), formatar_numero(r$sjr, 3)), collapse = " · ")
        st <- STATUS$elegivel
      }
    }
    art$status[i] <- st
  }

  art$nota <- art$p_num / art$p_den
  art$atinge_minimo <- !is.na(art$p_num) &
    fracao_maior_igual(art$p_num, art$p_den, pc$minimo_individual[["num"]], pc$minimo_individual[["den"]])
  art$selecionada <- rep(FALSE, n)
  art$ordem <- rep(NA_integer_, n)

  eleg <- which(art$status == STATUS$elegivel)
  if (length(eleg)) {
    o <- eleg[order(-art$nota[eleg], -art$ano[eleg], art$titulo[eleg])]
    sel <- o[seq_len(min(pc$n_artigos, length(o)))]
    art$selecionada[sel] <- TRUE
    art$ordem[o] <- seq_along(o)
  } else sel <- integer()

  art$pontos <- ifelse(art$selecionada & art$atinge_minimo, art$nota, 0)
  contam <- sel[art$atinge_minimo[sel]]
  cmp <- comparar_soma_fracoes(art$p_num[contam], art$p_den[contam],
                               pc$minimo_total[["num"]], pc$minimo_total[["den"]])
  soma <- sum(art$p_num[contam]) / 1000          # soma exata em milésimos
  minimo <- pc$minimo_total[["num"]] / pc$minimo_total[["den"]]
  soma_exib <- truncar(soma, 4)
  if (cmp >= 0 && soma_exib < minimo) soma_exib <- minimo
  if (cmp < 0 && soma_exib >= minimo) soma_exib <- minimo - 1e-4

  list(
    publicacoes = art,
    selecionadas = art[sel, , drop = FALSE],
    periodo = periodo,
    anos_com_dados = anos_dados,
    anos_sem_dados = setdiff(periodo$anos, anos_db),
    n_total = n,
    n_no_periodo = sum(!is.na(art$ano) & art$ano %in% periodo$anos & is.na(art$duplicada_de)),
    n_elegiveis = length(eleg),
    n_pontuando = sum(art$selecionada & art$atinge_minimo),
    n_elegiveis_acima_minimo = sum(art$status == STATUS$elegivel & art$atinge_minimo),
    soma = soma,
    soma_exibicao = soma_exib,
    minimo = minimo,
    comparacao = cmp,
    atende = cmp >= 0,
    falta = if (cmp < 0) max(0, minimo - soma) else 0
  )
}

#' Avaliação completa.
avaliar_credenciamento <- function(curriculo, data_solicitacao, ocorrencias, con,
                                   cfg = config_regras(), cache_titulos = NULL) {
  prep <- preparar_publicacoes(curriculo, con, cfg, cache_titulos)
  per <- calcular_periodo(data_solicitacao, ocorrencias, cfg)
  r <- pontuar_publicacoes(prep, per, con, cfg)
  list(
    nome = curriculo$nome,
    data_atualizacao_lattes = curriculo$data_atualizacao,
    cenarios = list(principal = r),
    veredito = if (r$atende) "atende" else "nao_atende",
    config = cfg,
    gerado_em = Sys.time()
  )
}

#' Lista consolidada de alertas para exibição.
alertas_avaliacao <- function(res) {
  pub <- res$publicacoes
  if (!nrow(pub)) return(data.frame(id = integer(), titulo = character(), alerta = character()))
  lin <- lapply(seq_len(nrow(pub)), function(i) {
    a <- pub$alertas[[i]]
    if (!length(a)) return(NULL)
    data.frame(id = pub$id[i], titulo = pub$titulo[i], status = pub$status[i], alerta = a,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, lin)
  if (is.null(out)) data.frame(id = integer(), titulo = character(), status = character(), alerta = character()) else out
}

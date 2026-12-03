# =============================================================================
# periodo.R — Período de avaliação e ampliações por licenças/condições
# -----------------------------------------------------------------------------
# Regras (todas confirmadas pelo professor, exceto onde indicado):
#   - Período-base: os 4 anos civis completos anteriores ao ano da solicitação
#     (a janela termina em 31/12 do ano anterior).
#   - Parentalidade: +50% do período-base (+2 anos) POR licença.
#   - PcD (docente, cônjuge ou dependente): +50% do período-base (+2 anos) POR
#     condição; a condição do próprio docente conta uma vez [TÉCNICA].
#   - Licença médica: + tempo equivalente à duração da licença [REGULAMENTO].
#   - Licenças no mesmo período (datas sobrepostas) contam uma única vez: duas
#     parentalidades sobrepostas = +2 anos; dias de licença médica que coincidem
#     com outra licença não são somados de novo.
#   - Ampliações de situações diferentes são somadas [GRUPO].
#   - Só contam ocorrências dentro do período de análise. Se uma ampliação
#     estender o período e nele houver outra ocorrência, ela também conta: o
#     período é recalculado até não haver mais mudanças.
#   - Ampliação fracionária: o ano parcialmente coberto entra no período.
# =============================================================================

ocorrencias_vazias <- function() {
  data.frame(id = integer(), tipo = character(), inicio = as.Date(character()),
             fim = as.Date(character()), stringsAsFactors = FALSE)
}

#' Anos civis que têm alguma parte dentro da janela [inicio, fim].
anos_na_janela <- function(inicio, fim) {
  a0 <- as.integer(format(inicio, "%Y")); a1 <- as.integer(format(fim, "%Y"))
  if (a1 < a0) return(integer())
  a0:a1
}

#' Validação das datas e do tipo de cada ocorrência (independe do período).
validar_ocorrencias <- function(oc, data_solicitacao) {
  if (is.null(oc) || nrow(oc) == 0) {
    o <- ocorrencias_vazias()
    o$valida <- logical(); o$motivo <- character()
    return(o)
  }
  oc$inicio <- as.Date(oc$inicio); oc$fim <- as.Date(oc$fim)
  oc$valida <- TRUE; oc$motivo <- ""
  for (i in seq_len(nrow(oc))) {
    tp <- oc$tipo[i]; ini <- oc$inicio[i]; fi <- oc$fim[i]
    problema <- NULL
    if (!tp %in% TIPOS_OCORRENCIA) problema <- "tipo de ocorrência desconhecido"
    else if (tp %in% c("parentalidade", "medica") && (is.na(ini) || is.na(fi)))
      problema <- "informe as datas de início e de término"
    else if (!is.na(ini) && !is.na(fi) && fi < ini)
      problema <- "a data de término é anterior à de início"
    else if (!is.na(ini) && ini > data_solicitacao)
      problema <- "a ocorrência começa depois da data da solicitação"
    if (!is.null(problema)) { oc$valida[i] <- FALSE; oc$motivo[i] <- paste0("Não considerada: ", problema) }
  }
  oc
}

#' A ocorrência tem alguma intersecção com a janela? (sem datas = contínua)
coincide_janela <- function(oc, inicio, fim) {
  if (!nrow(oc)) return(logical())
  ini <- oc$inicio; fi <- oc$fim
  ini[is.na(ini)] <- as.Date("1900-01-01"); fi[is.na(fi)] <- as.Date("2999-12-31")
  fi >= inicio & ini <= fim
}

#' Ampliação produzida por um conjunto de ocorrências (índices em `idx`).
calcular_ampliacao <- function(oc, idx, meses_base, lc) {
  acrescimo <- rep("", nrow(oc))
  componentes <- data.frame(categoria = character(), meses = integer(), dias = integer(),
                            descricao = character(), stringsAsFactors = FALSE)
  m50 <- function(p) as.integer(round(p * meses_base))

  # -------------------------------------------------------- parentalidade
  # [CONFIRMADO] cada licença acrescenta +2 anos, mas licenças no MESMO período
  # (datas que se sobrepõem) contam uma única vez.
  par <- idx[oc$tipo[idx] == "parentalidade"]
  par <- par[order(oc$inicio[par], oc$fim[par])]
  if (length(par)) {
    m_un <- m50(lc$parentalidade_percentual)
    grupo <- integer(length(par)); g <- 0L; fim_g <- as.Date(-Inf)
    for (k in seq_along(par)) {
      if (k == 1 || oc$inicio[par[k]] > fim_g) { g <- g + 1L; fim_g <- oc$fim[par[k]] }
      else fim_g <- max(fim_g, oc$fim[par[k]])
      grupo[k] <- g
    }
    n_cont <- if (isTRUE(lc$parentalidade_cumulativa)) g else 1L
    for (k in seq_along(par)) acrescimo[par[k]] <-
      if (duplicated(grupo)[k]) "Mesmo período de outra licença-parentalidade: contada uma única vez"
      else if (grupo[k] <= n_cont) paste0("+", formatar_duracao(m_un), " (50% do período-base)")
      else "Já contemplada: a ampliação por parentalidade é concedida uma única vez"
    componentes[nrow(componentes) + 1, ] <- list(
      "Parentalidade", m_un * n_cont, 0L,
      sprintf("%d licença(s)%s; +50%% do período-base para cada período distinto (%d × %s)", length(par),
              if (g < length(par)) sprintf(", em %d período(s) distinto(s)", g) else "", n_cont, formatar_duracao(m_un)))
  }

  # ------------------------------------------------------- licença médica
  # [REGULAMENTO] + duração da licença. [CONFIRMADO] dias que coincidem com outra
  # licença (médica ou parentalidade) contam uma única vez.
  med <- idx[oc$tipo[idx] == "medica"]
  if (length(med)) {
    efetivo <- subtrair_intervalos(oc$inicio[med], oc$fim[med], oc$inicio[par], oc$fim[par])
    for (k in med) {
      d <- duracao_meses_dias(oc$inicio[k], oc$fim[k])
      sob_par <- length(par) && any(oc$inicio[par] <= oc$fim[k] & oc$fim[par] >= oc$inicio[k])
      acrescimo[k] <- paste0("+", formatar_duracao(d[["meses"]], d[["dias"]]), " (duração da licença)",
                             if (sob_par) "; dias coincidentes com licença-parentalidade não contam" else "")
    }
    dur <- if (nrow(efetivo)) t(vapply(seq_len(nrow(efetivo)), function(i)
      duracao_meses_dias(efetivo$inicio[i], efetivo$fim[i]), integer(2))) else matrix(0L, 0, 2)
    tot_m <- sum(dur[, 1]); tot_d <- sum(dur[, 2])
    dias_brutos <- sum(as.integer(oc$fim[med] - oc$inicio[med]) + 1L)
    dias_efetivos <- if (nrow(efetivo)) sum(as.integer(efetivo$fim - efetivo$inicio) + 1L) else 0L
    nota <- if (dias_efetivos < dias_brutos)
      sprintf("; %d dia(s) no mesmo período de outra licença contados uma única vez", dias_brutos - dias_efetivos) else ""
    componentes[nrow(componentes) + 1, ] <- list(
      "Licença médica", as.integer(tot_m), as.integer(tot_d),
      sprintf("%d licença(s) médica(s), somando %s%s", length(med), formatar_duracao(tot_m, tot_d), nota))
  }

  # ------------------------------------------------------------------ PcD
  pcd <- idx[grepl("^pcd_", oc$tipo[idx])]
  if (length(pcd)) {
    m_un <- m50(lc$pcd_percentual)
    # a condição do próprio docente conta uma vez, mesmo se cadastrada repetida
    docente <- pcd[oc$tipo[pcd] == "pcd_docente"]
    repetidas <- docente[-1]
    contam <- setdiff(pcd, repetidas)
    if (!isTRUE(lc$pcd_cumulativa)) contam <- contam[1]
    for (k in pcd) acrescimo[k] <- if (k %in% contam)
      paste0("+", formatar_duracao(m_un), " (50% do período-base)") else if (k %in% repetidas)
      "Já contemplada: a condição PcD do próprio docente é contada uma única vez" else
      "Já contemplada: a ampliação por PcD é aplicada uma única vez"
    componentes[nrow(componentes) + 1, ] <- list(
      "PcD / cuidados especiais", m_un * length(contam), 0L,
      sprintf("%d condição(ões); +50%% do período-base para cada uma (%d × %s)", length(pcd), length(contam), formatar_duracao(m_un)))
  }

  list(componentes = componentes, acrescimo = acrescimo,
       meses = as.integer(sum(componentes$meses)), dias = as.integer(sum(componentes$dias)))
}

#' Calcula o período de avaliação.
calcular_periodo <- function(data_solicitacao, ocorrencias = NULL, cfg = config_regras()) {
  D <- as.Date(data_solicitacao)
  if (length(D) != 1 || is.na(D)) erro_usuario("Informe uma data de solicitação válida.")
  lc <- cfg$licencas
  meses_base <- 12L * cfg$periodo$anos_base

  fim_janela <- as.Date(sprintf("%d-12-31", as.integer(format(D, "%Y")) - 1L))
  inicio_base <- somar_meses(fim_janela + 1, -meses_base)

  oc <- validar_ocorrencias(ocorrencias, D)

  # Cascata: começa com as ocorrências do período-base; cada ampliação pode
  # trazer novas ocorrências para dentro do período, até estabilizar.
  inicio_atual <- inicio_base
  consid <- oc$valida & coincide_janela(oc, inicio_atual, fim_janela)
  rodadas <- 0L
  repeat {
    rodadas <- rodadas + 1L
    amp <- calcular_ampliacao(oc, which(consid), meses_base, lc)
    inicio_atual <- somar_meses(inicio_base, -amp$meses) - amp$dias
    novo <- oc$valida & coincide_janela(oc, inicio_atual, fim_janela)
    if (identical(novo, consid) || rodadas > nrow(oc) + 1L) break
    consid <- novo
  }

  oc$considerada <- consid
  oc$via_ampliacao <- consid & !coincide_janela(oc, inicio_base, fim_janela)
  oc$acrescimo <- amp$acrescimo
  fora <- oc$valida & !consid
  oc$motivo[fora] <- sprintf("Não considerada: fora do período de análise (%s a %s)",
                             formatar_data(inicio_atual), formatar_data(fim_janela))
  oc$acrescimo[oc$via_ampliacao] <- paste0(oc$acrescimo[oc$via_ampliacao],
                                           " — conta por estar dentro do período já ampliado")

  list(
    data_solicitacao = D,
    fim_janela = fim_janela,
    inicio_base = inicio_base,
    inicio_ajustado = inicio_atual,
    anos_base = anos_na_janela(inicio_base, fim_janela),
    anos = anos_na_janela(inicio_atual, fim_janela),
    duracao_base_meses = meses_base,
    ampliacao_meses = amp$meses,
    ampliacao_dias = amp$dias,
    ampliacao_texto = formatar_duracao(amp$meses, amp$dias),
    duracao_total_texto = formatar_duracao(meses_base + amp$meses, amp$dias),
    componentes = amp$componentes,
    ocorrencias = oc,
    tem_pcd = any(consid & grepl("^pcd_", oc$tipo)),
    rodadas = rodadas
  )
}

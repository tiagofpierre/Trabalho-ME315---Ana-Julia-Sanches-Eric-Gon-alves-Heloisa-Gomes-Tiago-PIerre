# =============================================================================
# config.R — Parâmetros das regras de credenciamento
# -----------------------------------------------------------------------------
# Todos os pontos do regulamento que ainda dependem de confirmação do professor
# (ver docs/PENDENCIAS.md) estão concentrados aqui. Alterar um valor nesta lista
# altera o comportamento do sistema sem mexer no restante do código.
# Regras marcadas [CONFIRMADO PELO PROFESSOR] não devem ser alteradas.
#
# Legenda da origem de cada regra:
#   [REGULAMENTO] texto do regulamento do PPGE
#   [GRUPO]       decisão já tomada pelo grupo
#   [TÉCNICA]     decisão técnica do desenvolvimento (registrada em PENDENCIAS)
# =============================================================================

config_regras <- function() {
  list(
    # ---------------------------------------------------------------- pontuação
    pontuacao = list(
      # [REGULAMENTO] até quatro artigos
      n_artigos = 4L,
      # [REGULAMENTO] pontuação individual mínima: p_i >= 0,25 (fração exata 1/4)
      minimo_individual = c(num = 1, den = 4),
      # [REGULAMENTO] soma mínima: >= 1,25 (fração exata 5/4)
      minimo_total = c(num = 5, den = 4)
      # [CONFIRMADO PELO PROFESSOR] a nota p_i da revista é o valor da coluna SJR
      # dos arquivos do Scimago, e vale o MAIOR valor entre todos os anos do
      # período de análise: p_i = max{X_1, ..., X_n}, X_k = SJR no ano k.
      # (O valor SJR é o mesmo em todas as áreas em que a revista aparece.)
    ),

    # --------------------------------------------------------- elegibilidade
    elegibilidade = list(
      # [REGULAMENTO] "exclusivamente publicações em periódicos indexados no SJR"
      # [CONFIRMADO PELO PROFESSOR] só contam artigos de periódicos do Lattes do
      # docente; nada além disso: book series, anais de congresso, resumos e
      # artigos apenas aceitos (no prelo) NÃO contam.
      tipos_fonte_aceitos = c("journal", "trade journal"),
      naturezas_aceitas = c("COMPLETO"),
      incluir_aceitos = FALSE,
      # [TÉCNICA] periódico sem ISSN correspondente pode ser identificado pelo
      # título exato (normalizado). Sinalizado como "conferir" no resultado.
      permitir_correspondencia_por_titulo = TRUE,
      # [TÉCNICA] abaixo desta similaridade entre o título do Lattes e o do SJR,
      # uma correspondência por ISSN é sinalizada como possível inconsistência
      limiar_similaridade_titulo = 0.45
    ),

    # ------------------------------------------------------ período de análise
    periodo = list(
      # [REGULAMENTO + CONFIRMADO PELO PROFESSOR] período-base: os 4 anos civis
      # completos anteriores ao ano da solicitação. A janela termina sempre em
      # 31/12 do ano anterior (solicitação em qualquer data de 2026 -> 2022 a 2025).
      # [CONFIRMADO] Com ampliação que não é um número inteiro de anos (ex.:
      # licença médica de 6 meses), o ano parcialmente coberto entra no período.
      # [CONFIRMADO] Só contam licenças/condições dentro do período de análise;
      # se uma ampliação estender o período e nele houver outra licença, ela
      # também conta (o período é recalculado até estabilizar).
      anos_base = 4L
    ),

    # ---------------------------------------------------------------- licenças
    licencas = list(
      # [REGULAMENTO] parentalidade: +50% do período-base (+2 anos)
      parentalidade_percentual = 0.5,
      # [CONFIRMADO PELO PROFESSOR] as ampliações por parentalidade são
      # cumulativas: CADA licença válida acrescenta 50% do período-base.
      parentalidade_cumulativa = TRUE,
      # [REGULAMENTO] licença médica: + tempo equivalente à duração
      # [CONFIRMADO PELO PROFESSOR] licenças no mesmo período não se somam: são
      # contadas uma única vez (regra aplicada em R/periodo.R).
      # [CONFIRMADO PELO PROFESSOR] PcD: +50% do período-base (+2 anos, total de
      # 6 anos). A menção a "cinco anos" no regulamento foi erro de digitação.
      pcd_percentual = 0.5,
      # [CONFIRMADO PELO PROFESSOR] várias condições PcD (docente, cônjuge,
      # dependentes) são cumulativas: cada condição acrescenta +2 anos.
      # [TÉCNICA] a condição do próprio docente só pode ser contada uma vez.
      pcd_cumulativa = TRUE
    ),

    # ----------------------------------------------------------------- upload
    upload = list(
      tamanho_maximo_mb = 10,
      tamanho_max_descompactado_mb = 60,
      extensoes = c("xml", "zip")
    )
  )
}

# Rótulos legíveis para os tipos de ocorrência
TIPOS_OCORRENCIA <- c(
  "Licença relacionada à parentalidade" = "parentalidade",
  "Licença médica"                      = "medica",
  "Docente com deficiência (PcD)"       = "pcd_docente",
  "Cônjuge com deficiência ou condição que demande cuidados contínuos" = "pcd_conjuge",
  "Dependente com deficiência ou condição que demande cuidados contínuos" = "pcd_dependente"
)

rotulo_tipo <- function(tipo) {
  r <- names(TIPOS_OCORRENCIA)[match(tipo, TIPOS_OCORRENCIA)]
  ifelse(is.na(r), tipo, r)
}

categoria_tipo <- function(tipo) {
  ifelse(grepl("^pcd_", tipo), "pcd", tipo)
}

# =============================================================================
# importacao_sjr.R — Criação do banco SQLite a partir dos arquivos do Scimago
# -----------------------------------------------------------------------------
# Cada arquivo "scimagojr AAAA Subject Area - <Área>.csv" é o ranking SJR de uma
# área (Subject Area) em um ano. O mesmo periódico aparece em várias áreas e
# anos. O banco separa o que é do periódico (título, ISSNs), o que é do
# periódico em cada ano (SJR, quartil) e o que é da posição em cada ranking.
# =============================================================================

SCHEMA_VERSAO <- "1.2"

SCHEMA_SQL <- c(
  "PRAGMA foreign_keys = ON",

  "CREATE TABLE area (
     area_id INTEGER PRIMARY KEY,
     nome    TEXT NOT NULL UNIQUE
   )",

  "CREATE TABLE periodico (
     periodico_id       INTEGER PRIMARY KEY,      -- Sourceid do Scimago
     titulo             TEXT NOT NULL,
     titulo_normalizado TEXT NOT NULL,
     tipo               TEXT NOT NULL,            -- journal, book series, ...
     editora            TEXT,
     pais               TEXT
   )",
  "CREATE INDEX idx_periodico_titulo_norm ON periodico(titulo_normalizado)",

  "CREATE TABLE periodico_issn (
     issn         TEXT NOT NULL CHECK (length(issn) = 8),
     periodico_id INTEGER NOT NULL REFERENCES periodico(periodico_id),
     PRIMARY KEY (issn, periodico_id)
   ) WITHOUT ROWID",
  "CREATE INDEX idx_issn_periodico ON periodico_issn(periodico_id)",

  # Indicadores do periódico em cada edição anual (iguais em todas as áreas)
  "CREATE TABLE periodico_ano (
     periodico_id   INTEGER NOT NULL REFERENCES periodico(periodico_id),
     ano            INTEGER NOT NULL,
     sjr            REAL,                         -- NULL: sem SJR no ano
     melhor_quartil TEXT CHECK (melhor_quartil IN ('Q1','Q2','Q3','Q4')),
     h_index        INTEGER,
     categorias     TEXT,
     PRIMARY KEY (periodico_id, ano)
   ) WITHOUT ROWID",

  # Um registro por arquivo importado: tamanho do ranking da área no ano
  "CREATE TABLE area_ano (
     area_id        INTEGER NOT NULL REFERENCES area(area_id),
     ano            INTEGER NOT NULL,
     n_total        INTEGER NOT NULL,
     n_ranqueados   INTEGER NOT NULL,             -- linhas com SJR
     arquivo_origem TEXT NOT NULL,
     md5_arquivo    TEXT NOT NULL,
     lote           TEXT,                         -- lote de recebimento (MANIFESTO.csv)
     PRIMARY KEY (area_id, ano)
   ) WITHOUT ROWID",

  # Posição do periódico no ranking de cada área/ano
  "CREATE TABLE ranking_area (
     periodico_id INTEGER NOT NULL REFERENCES periodico(periodico_id),
     area_id      INTEGER NOT NULL,
     ano          INTEGER NOT NULL,
     posicao      INTEGER CHECK (posicao IS NULL OR posicao >= 1), -- NULL: sem SJR
     PRIMARY KEY (periodico_id, area_id, ano),
     FOREIGN KEY (area_id, ano) REFERENCES area_ano(area_id, ano)
   ) WITHOUT ROWID",
  "CREATE INDEX idx_ranking_ano ON ranking_area(ano, periodico_id)",

  "CREATE TABLE inconsistencia_importacao (
     inconsistencia_id INTEGER PRIMARY KEY,
     arquivo           TEXT,
     periodico_id      INTEGER,
     tipo              TEXT NOT NULL,
     detalhe           TEXT
   )",

  "CREATE TABLE metadados (chave TEXT PRIMARY KEY, valor TEXT)",

  # Visão auxiliar (exploração/relatórios): nota SJR de cada periódico por ano
  "CREATE VIEW vw_nota_sjr AS
   SELECT p.periodico_id, p.titulo, p.tipo, pa.ano, pa.sjr AS nota_sjr, pa.melhor_quartil
     FROM periodico_ano pa
     JOIN periodico p ON p.periodico_id = pa.periodico_id
    WHERE pa.sjr IS NOT NULL"
)

COLUNAS_SJR <- c("Rank", "Sourceid", "Title", "Type", "Issn", "Publisher",
                 "Open Access", "Open Access Diamond", "SJR", "SJR Best Quartile",
                 "H index", "Total Docs. (%s)", "Total Docs. (3years)", "Total Refs.",
                 "Total Citations (3years)", "Citable Docs. (3years)",
                 "Citations / Doc. (2years)", "Ref. / Doc.", "%Female", "Overton",
                 "Country", "Region", "Publisher", "Coverage", "Categories", "Areas")

PADRAO_NOME_ARQUIVO <- "^scimagojr\\s+(\\d{4})\\s+Subject Area\\s*-\\s*(.+)\\.csv$"

#' Leitor do CSV do Scimago (separador ";"), tolerante a uma falha conhecida
#' dos arquivos: alguns nomes de editora têm aspas internas SEM escape, por ex.
#'   "Publishing House "O-Kratkoe""      (os títulos usam o escape correto: "")
#' Regra: um campo entre aspas começa logo após ";" (ou no início da linha) e
#' termina na aspa seguida de ";" (ou do fim da linha). Dentro dele, "" vale
#' como uma aspa, e uma aspa isolada é texto. O arquivo original não é alterado.
#' Linhas que não seguem esta estrutura geram erro (nada é "adivinhado").
ler_csv_scimago <- function(caminho) {
  linhas <- readLines(caminho, encoding = "UTF-8", warn = FALSE)
  linhas <- linhas[nzchar(linhas)]
  if (length(linhas) < 2) stop("arquivo vazio ou sem dados")
  if (!all(validUTF8(linhas))) stop("codificação inválida (esperado UTF-8)")
  linhas[1] <- sub("^\ufeff", "", linhas[1])
  cab <- strsplit(linhas[1], ";", fixed = TRUE)[[1]]
  corpo <- linhas[-1]
  nc_cab <- length(cab)
  mat <- matrix(NA_character_, nrow = length(corpo), ncol = nc_cab)
  # Linhas sem aspas no meio de campos (a imensa maioria) seguem o CSV padrão e
  # são lidas pelo leitor rápido do R; as demais passam pelo leitor por campo.
  complexa <- grepl('(?<=[^;])"(?=[^;])', corpo, perl = TRUE)
  if (any(!complexa)) {
    idx <- which(!complexa)
    ncampos <- utils::count.fields(textConnection(corpo[idx]), sep = ";", quote = "\"",
                                   comment.char = "", blank.lines.skip = FALSE)
    if (any(is.na(ncampos) | ncampos != nc_cab)) {
      k <- which(is.na(ncampos) | ncampos != nc_cab)[1]
      stop(sprintf("linha %d tem %s campos (esperado %d)", idx[k] + 1,
                   if (is.na(ncampos[k])) "número indefinido de" else ncampos[k], nc_cab))
    }
    simples <- utils::read.table(text = corpo[idx], sep = ";", quote = "\"", header = FALSE,
                                 colClasses = "character", comment.char = "", na.strings = character(0),
                                 encoding = "UTF-8", stringsAsFactors = FALSE, fill = FALSE,
                                 blank.lines.skip = FALSE, col.names = paste0("V", seq_len(nc_cab)))
    if (nrow(simples) != sum(!complexa)) stop("número de linhas lidas não confere")
    mat[!complexa, ] <- as.matrix(simples)
  }
  n_sem_escape <- 0L
  if (any(complexa)) {
    cx <- corpo[complexa]
    padrao <- '(?:^|;)("(?:[^"]|"(?!;|$))*"|[^;"]*)'
    g <- gregexpr(padrao, cx, perl = TRUE)
    # a soma dos pedaços tem de reconstituir a linha inteira; senão, há aspas mal formadas
    completa <- vapply(g, function(z) sum(attr(z, "match.length")), 0) == nchar(cx)
    if (!all(completa))
      stop("linha(s) mal formada(s): ", paste(head(which(complexa)[!completa] + 1, 5), collapse = ", "))
    m <- regmatches(cx, g)
    nc <- lengths(m)
    if (any(nc != nc_cab))
      stop(sprintf("linha %d tem %d campos (esperado %d)", which(complexa)[nc != nc_cab][1] + 1,
                   nc[nc != nc_cab][1], nc_cab))
    v <- sub("^;", "", unlist(m, use.names = FALSE))
    aspado <- startsWith(v, '"')
    interno <- substr(v[aspado], 2, nchar(v[aspado]) - 1)
    sem_escape <- grepl('(?<!")"(?!")', gsub('""', "", interno, fixed = TRUE), perl = TRUE)
    v[aspado] <- gsub('""', '"', interno, fixed = TRUE)
    linha_de <- rep(seq_along(cx), nc)
    n_sem_escape <- length(unique(linha_de[aspado][sem_escape]))
    mat[complexa, ] <- matrix(v, ncol = nc_cab, byrow = TRUE)
  }
  df <- as.data.frame(mat, stringsAsFactors = FALSE)
  names(df) <- cab
  list(dados = df, linhas_aspas_sem_escape = n_sem_escape)
}

#' Lê e valida um arquivo do Scimago. Interrompe com erro se a estrutura não
#' for a esperada; problemas pontuais viram "inconsistências" registradas.
ler_arquivo_sjr <- function(caminho) {
  nome <- basename(caminho)
  m <- regmatches(nome, regexec(PADRAO_NOME_ARQUIVO, nome))[[1]]
  if (length(m) != 3) stop("Nome de arquivo fora do padrão esperado: ", nome)
  ano <- as.integer(m[2]); area <- trimws(m[3])

  lido <- tryCatch(ler_csv_scimago(caminho), error = function(e) stop("Estrutura inválida em ", nome, ": ", conditionMessage(e)))
  df <- lido$dados
  n_aspas <- lido$linhas_aspas_sem_escape
  esperado <- COLUNAS_SJR
  esperado[12] <- paste0("Total Docs. (", ano, ")")
  if (!identical(names(df), esperado)) {
    stop("Cabeçalho inesperado em ", nome,
         ". Verifique se o arquivo é uma exportação original do Scimago e se o ",
         "ano do nome do arquivo corresponde à coluna 'Total Docs.'.")
  }

  rank <- as.integer(df$Rank)
  if (anyNA(rank) || !identical(rank, seq_len(nrow(df))))
    stop("Coluna Rank não é sequencial em ", nome)

  if (anyNA(suppressWarnings(as.numeric(df$Sourceid))))
    stop("Sourceid não numérico em ", nome)
  if (anyDuplicated(df$Sourceid)) stop("Periódico repetido no mesmo ranking em ", nome)
  sjr_txt <- trimws(df$SJR)
  if (any(nzchar(sjr_txt) & !grepl("^[0-9]+(,[0-9]+)?$", sjr_txt)))
    stop("Valores de SJR fora do formato numérico esperado em ", nome)
  sjr <- suppressWarnings(as.numeric(sub(",", ".", sjr_txt, fixed = TRUE)))
  tem_sjr <- !is.na(sjr)
  k <- sum(tem_sjr)
  if (k > 0 && !all(tem_sjr[seq_len(k)]))
    stop("Linhas sem SJR intercaladas no ranking em ", nome)

  quartil <- ifelse(df[["SJR Best Quartile"]] %in% c("Q1", "Q2", "Q3", "Q4"),
                    df[["SJR Best Quartile"]], NA_character_)

  list(
    arquivo = nome, ano = ano, area = area, md5 = unname(tools::md5sum(caminho)),
    linhas_aspas_corrigidas = n_aspas,
    dados = data.frame(
      periodico_id = as.numeric(df$Sourceid),
      posicao      = ifelse(tem_sjr, rank, NA_integer_),
      titulo       = df$Title,
      tipo         = df$Type,
      issn_bruto   = df$Issn,
      editora      = df[[6]],
      pais         = df$Country,
      sjr          = sjr,
      quartil      = quartil,
      h_index      = suppressWarnings(as.integer(df[["H index"]])),
      categorias   = df$Categories,
      stringsAsFactors = FALSE
    )
  )
}

#' Cria o banco SQLite completo a partir de uma pasta com os CSVs.
#' O banco é montado em arquivo temporário e só substitui o destino ao final,
#' para nunca deixar um banco pela metade.
construir_banco <- function(dir_csv, caminho_db, verbose = TRUE, verificar_manifesto = TRUE) {
  arquivos <- list.files(dir_csv, pattern = "\\.csv$", full.names = TRUE)
  arquivos <- arquivos[grepl(PADRAO_NOME_ARQUIVO, basename(arquivos))]
  if (length(arquivos) == 0) stop("Nenhum arquivo do Scimago encontrado em ", dir_csv)

  msg <- function(...) if (verbose) message(...)
  t0 <- Sys.time()

  # Integridade: o mesmo conteúdo não pode entrar duas vezes, e os arquivos
  # precisam bater com o MANIFESTO.csv (quando existir).
  md5s <- unname(tools::md5sum(arquivos))
  if (anyDuplicated(md5s))
    stop("Arquivos com conteúdo idêntico (duplicados): ",
         paste(basename(arquivos[md5s %in% md5s[duplicated(md5s)]]), collapse = "; "))
  manifesto <- ler_manifesto(dir_csv)
  if (!is.null(manifesto) && verificar_manifesto) verificar_contra_manifesto(arquivos, md5s, manifesto)

  msg("Lendo ", length(arquivos), " arquivos...")
  lidos <- lapply(arquivos, ler_arquivo_sjr)

  chaves <- vapply(lidos, function(l) paste(l$ano, l$area), "")
  if (anyDuplicated(chaves))
    stop("Há mais de um arquivo para a mesma área e ano: ",
         paste(unique(chaves[duplicated(chaves)]), collapse = "; "))

  # ---------------------------------------------------------------- áreas
  areas <- sort(unique(vapply(lidos, `[[`, "", "area")))
  tab_area <- data.frame(area_id = seq_along(areas), nome = areas)

  # ------------------------------------------------------- empilha os dados
  todos <- do.call(rbind, lapply(lidos, function(l) {
    cbind(l$dados, ano = l$ano, area_id = match(l$area, areas), arquivo = l$arquivo)
  }))

  # ----------------------------------------------------------- periódicos
  ord <- order(todos$periodico_id, -todos$ano)
  ult <- todos[ord, ][!duplicated(todos$periodico_id[ord]), ]
  tab_periodico <- data.frame(
    periodico_id = ult$periodico_id, titulo = ult$titulo,
    titulo_normalizado = normalizar_texto(ult$titulo),
    tipo = ult$tipo, editora = ult$editora, pais = ult$pais
  )

  # ------------------------------------------------------------------ ISSN
  # união dos ISSNs informados em TODOS os anos (um periódico pode mudar de ISSN)
  pares <- unique(todos[c("periodico_id", "issn_bruto")])
  lista_pares <- separar_issns(pares$issn_bruto)
  tab_issn <- unique(data.frame(
    issn = unlist(lista_pares),
    periodico_id = rep(pares$periodico_id, lengths(lista_pares))
  ))
  por_id <- split(tab_issn$issn, as.character(tab_issn$periodico_id))
  issn_lista <- unname(por_id[as.character(ult$periodico_id)])
  issn_lista[vapply(issn_lista, is.null, logical(1))] <- list(character())

  # ------------------------------------------------------- inconsistências
  inc <- list()
  sem_issn <- ult$periodico_id[lengths(issn_lista) == 0]
  if (length(sem_issn))
    inc[[length(inc) + 1]] <- data.frame(
      arquivo = NA, periodico_id = sem_issn, tipo = "sem_issn",
      detalhe = "Periódico sem ISSN no Scimago (só pode ser identificado pelo título)")
  dv_inval <- tab_issn[!issn_valido(tab_issn$issn), ]
  if (nrow(dv_inval))
    inc[[length(inc) + 1]] <- data.frame(
      arquivo = NA, periodico_id = dv_inval$periodico_id, tipo = "issn_digito_invalido",
      detalhe = paste("ISSN", dv_inval$issn, "com dígito verificador inválido"))
  compartilhado <- tab_issn$issn[duplicated(tab_issn$issn)]
  if (length(compartilhado)) {
    x <- tab_issn[tab_issn$issn %in% compartilhado, ]
    inc[[length(inc) + 1]] <- data.frame(
      arquivo = NA, periodico_id = x$periodico_id, tipo = "issn_compartilhado",
      detalhe = paste("ISSN", x$issn, "aparece em mais de um periódico"))
  }
  aspas <- Filter(function(l) l$linhas_aspas_corrigidas > 0, lidos)
  if (length(aspas))
    inc[[length(inc) + 1]] <- data.frame(
      arquivo = vapply(aspas, `[[`, "", "arquivo"), periodico_id = NA, tipo = "aspas_nao_escapadas",
      detalhe = sprintf("%d linha(s) com aspas internas sem escape (nome da editora); lidas como texto",
                        vapply(aspas, `[[`, 0L, "linhas_aspas_corrigidas")))
  tipos_conhecidos <- c("journal", "book series", "conference and proceedings", "trade journal")
  tipo_estranho <- unique(todos[!todos$tipo %in% tipos_conhecidos, c("periodico_id", "tipo")])
  if (nrow(tipo_estranho))
    inc[[length(inc) + 1]] <- data.frame(arquivo = NA, periodico_id = tipo_estranho$periodico_id,
      tipo = "tipo_fonte_desconhecido", detalhe = paste("Tipo de fonte não previsto:", tipo_estranho$tipo))
  tab_inc <- if (length(inc)) do.call(rbind, inc) else
    data.frame(arquivo = character(), periodico_id = numeric(), tipo = character(), detalhe = character())

  # ---------------------------------------------------- periódico por ano
  pa <- todos[!duplicated(todos[c("periodico_id", "ano")]), ]
  tab_pa <- data.frame(periodico_id = pa$periodico_id, ano = pa$ano, sjr = pa$sjr,
                       melhor_quartil = pa$quartil, h_index = pa$h_index,
                       categorias = pa$categorias)

  # ---------------------------------------------------------- área por ano
  tab_area_ano <- do.call(rbind, lapply(lidos, function(l) data.frame(
    area_id = match(l$area, areas), ano = l$ano, n_total = nrow(l$dados),
    n_ranqueados = sum(!is.na(l$dados$posicao)), arquivo_origem = l$arquivo,
    md5_arquivo = l$md5,
    lote = if (is.null(manifesto)) NA_character_ else manifesto$lote[match(l$arquivo, manifesto$arquivo)])))

  tab_ranking <- data.frame(periodico_id = todos$periodico_id, area_id = todos$area_id,
                            ano = todos$ano, posicao = todos$posicao)

  # ------------------------------------------------------------- gravação
  tmp <- paste0(caminho_db, ".tmp")
  if (file.exists(tmp)) file.remove(tmp)
  dir.create(dirname(caminho_db), showWarnings = FALSE, recursive = TRUE)
  con <- DBI::dbConnect(RSQLite::SQLite(), tmp, bigint = "numeric")
  ok <- FALSE
  on.exit({
    DBI::dbDisconnect(con)
    if (!ok && file.exists(tmp)) file.remove(tmp)
  }, add = TRUE)

  for (s in SCHEMA_SQL) DBI::dbExecute(con, s)
  DBI::dbWithTransaction(con, {
    DBI::dbAppendTable(con, "area", tab_area)
    DBI::dbAppendTable(con, "periodico", tab_periodico)
    DBI::dbAppendTable(con, "periodico_issn", tab_issn)
    DBI::dbAppendTable(con, "periodico_ano", tab_pa)
    DBI::dbAppendTable(con, "area_ano", tab_area_ano)
    DBI::dbAppendTable(con, "ranking_area", tab_ranking)
    DBI::dbAppendTable(con, "inconsistencia_importacao", tab_inc)
    meta <- data.frame(
      chave = c("schema_versao", "construido_em", "n_arquivos", "anos", "n_areas",
                "n_periodicos", "fonte", "lotes"),
      valor = c(SCHEMA_VERSAO, format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
                length(arquivos), paste(sort(unique(tab_area_ano$ano)), collapse = ","),
                length(areas), nrow(tab_periodico),
                "SCImago Journal & Country Rank — arquivos fornecidos pelo professor",
                if (is.null(manifesto)) "sem manifesto" else {
                  mo <- manifesto[order(as.integer(manifesto$lote)), ]
                  paste(unique(paste0("lote ", mo$lote, ": ", mo$origem, " (recebido em ", mo$recebido_em, ")")),
                        collapse = " | ")
                }))
    DBI::dbAppendTable(con, "metadados", meta)
  })
  fk <- DBI::dbGetQuery(con, "PRAGMA foreign_key_check")
  if (nrow(fk) > 0) stop("Violação de chave estrangeira na importação (", nrow(fk), " linhas)")
  DBI::dbExecute(con, "ANALYZE")
  DBI::dbExecute(con, "VACUUM")
  DBI::dbDisconnect(con)
  on.exit()
  if (file.exists(caminho_db)) file.remove(caminho_db)
  file.rename(tmp, caminho_db)
  ok <- TRUE

  resumo <- list(arquivos = length(arquivos), areas = length(areas),
                 anos = sort(unique(tab_area_ano$ano)),
                 periodicos = nrow(tab_periodico), issns = nrow(tab_issn),
                 linhas_ranking = nrow(tab_ranking), inconsistencias = nrow(tab_inc),
                 segundos = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1))
  msg(sprintf("Banco criado em %s: %d periódicos, %d linhas de ranking, %d inconsistências registradas (%.1fs).",
              caminho_db, resumo$periodicos, resumo$linhas_ranking, resumo$inconsistencias, resumo$segundos))
  invisible(resumo)
}


# =============================================================================
# Manifesto e incorporação de novos lotes de arquivos
# -----------------------------------------------------------------------------
# data-raw/sjr/MANIFESTO.csv registra, para cada CSV original: ano, área, MD5,
# tamanho, número de linhas, lote, origem e datas. Os CSVs nunca são editados.
# =============================================================================

COLUNAS_MANIFESTO <- c("arquivo", "ano", "area", "md5", "bytes", "linhas", "lote",
                       "origem", "recebido_em", "incorporado_em")

ler_manifesto <- function(dir_csv) {
  f <- file.path(dir_csv, "MANIFESTO.csv")
  if (!file.exists(f)) return(NULL)
  m <- utils::read.csv(f, colClasses = "character", fileEncoding = "UTF-8", check.names = FALSE)
  if (!identical(names(m), COLUNAS_MANIFESTO)) stop("MANIFESTO.csv com colunas inesperadas em ", dir_csv)
  m
}

escrever_manifesto <- function(m, dir_csv) {
  m <- m[order(as.integer(m$ano), m$area), COLUNAS_MANIFESTO]
  utils::write.csv(m, file.path(dir_csv, "MANIFESTO.csv"), row.names = FALSE, fileEncoding = "UTF-8")
}

verificar_contra_manifesto <- function(arquivos, md5s, manifesto) {
  nomes <- basename(arquivos)
  sem_registro <- setdiff(nomes, manifesto$arquivo)
  if (length(sem_registro))
    stop("Arquivos sem registro no MANIFESTO.csv (incorpore-os com scripts/incorporar_lote_sjr.R): ",
         paste(sem_registro, collapse = "; "))
  faltando <- setdiff(manifesto$arquivo, nomes)
  if (length(faltando))
    stop("Arquivos registrados no MANIFESTO.csv que não estão na pasta: ", paste(faltando, collapse = "; "))
  alterados <- nomes[md5s != manifesto$md5[match(nomes, manifesto$arquivo)]]
  if (length(alterados))
    stop("Arquivos alterados desde o registro no manifesto (MD5 diferente): ", paste(alterados, collapse = "; "))
  invisible(TRUE)
}

#' Incorpora um lote de CSVs do Scimago à pasta de dados brutos.
#'
#' Para cada arquivo do lote:
#'  - valida a estrutura (mesmas regras da importação);
#'  - mesmo ano/área e mesmo conteúdo de um arquivo já registrado: "duplicado" (ignorado);
#'  - mesmo ano/área com conteúdo diferente: "conflito" (nada é copiado);
#'  - mesmo conteúdo com outro ano/área: "conflito";
#'  - caso contrário: "novo" (copiado sem alteração e registrado no manifesto).
#' Se houver arquivo inválido ou conflito, a operação é cancelada por inteiro.
incorporar_lote_sjr <- function(dir_lote, dir_destino, origem, recebido_em = Sys.Date(),
                                lote = NULL, verbose = TRUE) {
  msg <- function(...) if (verbose) message(...)
  todos <- list.files(dir_lote, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE, ignore.case = TRUE)
  arquivos <- todos[grepl(PADRAO_NOME_ARQUIVO, basename(todos))]
  fora_padrao <- setdiff(basename(todos), basename(arquivos))
  if (length(arquivos) == 0) stop("Nenhum arquivo no padrão do Scimago em ", dir_lote)
  dir.create(dir_destino, showWarnings = FALSE, recursive = TRUE)

  man <- ler_manifesto(dir_destino)
  if (is.null(man)) {
    existentes <- list.files(dir_destino, pattern = PADRAO_NOME_ARQUIVO)
    if (length(existentes))
      stop("A pasta de destino já tem CSVs sem MANIFESTO.csv; não é possível garantir a origem.")
    man <- as.data.frame(stats::setNames(replicate(length(COLUNAS_MANIFESTO), character(), simplify = FALSE),
                                         COLUNAS_MANIFESTO), stringsAsFactors = FALSE)
  }
  lote <- as.character(lote %||% (max(c(0L, suppressWarnings(as.integer(man$lote))), na.rm = TRUE) + 1L))

  dec <- data.frame(arquivo = basename(arquivos), ano = NA_character_, area = NA_character_,
                    md5 = unname(tools::md5sum(arquivos)), linhas = NA_integer_,
                    situacao = NA_character_, detalhe = "", stringsAsFactors = FALSE)
  for (i in seq_along(arquivos)) {
    l <- tryCatch(ler_arquivo_sjr(arquivos[i]), error = function(e) e)
    if (inherits(l, "error")) {
      dec$situacao[i] <- "invalido"; dec$detalhe[i] <- conditionMessage(l); next
    }
    dec$ano[i] <- as.character(l$ano); dec$area[i] <- l$area; dec$linhas[i] <- nrow(l$dados)
    mesma_chave <- which(man$ano == dec$ano[i] & man$area == dec$area[i])
    mesmo_md5 <- which(man$md5 == dec$md5[i])
    if (length(mesma_chave) && man$md5[mesma_chave[1]] == dec$md5[i]) {
      dec$situacao[i] <- "duplicado"
      dec$detalhe[i] <- paste("idêntico (MD5) ao arquivo já registrado no lote", man$lote[mesma_chave[1]])
    } else if (length(mesma_chave)) {
      dec$situacao[i] <- "conflito"
      dec$detalhe[i] <- "já existe arquivo para este ano e área com conteúdo diferente"
    } else if (length(mesmo_md5)) {
      dec$situacao[i] <- "conflito"
      dec$detalhe[i] <- paste("conteúdo idêntico ao de", man$arquivo[mesmo_md5[1]], "(outro ano/área)")
    } else dec$situacao[i] <- "novo"
  }
  # duplicidades dentro do próprio lote
  novos <- which(dec$situacao == "novo")
  ch <- paste(dec$ano, dec$area)
  rep_lote <- novos[duplicated(ch[novos]) | duplicated(ch[novos], fromLast = TRUE) |
                      duplicated(dec$md5[novos]) | duplicated(dec$md5[novos], fromLast = TRUE)]
  dec$situacao[rep_lote] <- "conflito"
  dec$detalhe[rep_lote] <- "repetido dentro do próprio lote"

  problemas <- dec[dec$situacao %in% c("invalido", "conflito"), ]
  if (nrow(problemas)) {
    stop("Lote recusado; nada foi copiado. Problemas:\n",
         paste0(" - ", problemas$arquivo, ": ", problemas$situacao, " (", problemas$detalhe, ")", collapse = "\n"))
  }
  novos <- which(dec$situacao == "novo")
  for (i in novos) {
    destino <- file.path(dir_destino, dec$arquivo[i])
    if (file.exists(destino)) stop("Já existe um arquivo com o nome ", dec$arquivo[i], " no destino.")
    file.copy(arquivos[i], destino, copy.date = TRUE)
    if (unname(tools::md5sum(destino)) != dec$md5[i]) stop("Falha ao copiar ", dec$arquivo[i])
  }
  if (length(novos)) {
    add <- data.frame(arquivo = dec$arquivo[novos], ano = dec$ano[novos], area = dec$area[novos],
                      md5 = dec$md5[novos], bytes = as.character(file.size(arquivos[novos])),
                      linhas = as.character(dec$linhas[novos]), lote = lote, origem = origem,
                      recebido_em = as.character(recebido_em), incorporado_em = as.character(Sys.Date()),
                      stringsAsFactors = FALSE)
    escrever_manifesto(rbind(man, add), dir_destino)
  }
  msg(sprintf("Lote %s: %d arquivo(s) novo(s), %d duplicado(s) ignorado(s), %d fora do padrão de nome ignorado(s).",
              lote, length(novos), sum(dec$situacao == "duplicado"), length(fora_padrao)))
  attr(dec, "fora_padrao") <- fora_padrao
  invisible(dec)
}

# =============================================================================
# lattes.R — Leitura do currículo Lattes (XML exportado pela Plataforma Lattes)
# -----------------------------------------------------------------------------
# Por que XML e não PDF: o XML exportado pelo Lattes é estruturado (cada artigo
# tem título, ano, periódico, ISSN e DOI em campos próprios). O PDF/RTF é só
# texto diagramado: a extração dependeria de heurísticas frágeis e o ISSN nem
# sempre aparece. Por isso o sistema aceita apenas o XML (ou o .zip que o
# Lattes gera contendo o XML).
#
# Minimização de dados (LGPD): só são extraídos o nome, a data de atualização
# do currículo e os artigos. CPF, endereço, data de nascimento e demais dados
# pessoais presentes no XML NÃO são lidos nem mantidos.
# =============================================================================

#' Erro com mensagem destinada ao usuário final (exibida na interface).
erro_usuario <- function(msg) {
  stop(structure(class = c("erro_usuario", "error", "condition"),
                 list(message = msg, call = NULL)))
}

detectar_formato <- function(caminho) {
  con <- file(caminho, "rb"); on.exit(close(con))
  b <- readBin(con, "raw", n = 512)
  if (length(b) == 0) return("vazio")
  if (length(b) >= 4 && identical(b[1:4], as.raw(c(0x50, 0x4b, 0x03, 0x04)))) return("zip")
  if (length(b) >= 4 && identical(b[1:4], charToRaw("%PDF"))) return("pdf")
  if (length(b) >= 3 && identical(b[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) b <- b[-(1:3)]
  ini <- rawToChar(b[b != as.raw(0)][seq_len(min(64, sum(b != as.raw(0))))])
  if (grepl("^\\s*<", ini, useBytes = TRUE)) return("xml")
  if (grepl("^\\{\\\\rtf", ini, useBytes = TRUE)) return("rtf")
  "desconhecido"
}

MSG_COMO_EXPORTAR <- paste(
  "Para obter o arquivo correto: acesse lattes.cnpq.br, clique em 'Atualizar currículo',",
  "use o ícone 'Exportar' e escolha a opção XML. Envie o arquivo .zip baixado",
  "(ou o curriculo.xml que está dentro dele).")

#' Extrai o XML de um .zip com proteções contra arquivos maliciosos.
extrair_xml_do_zip <- function(caminho, limite_mb) {
  lista <- tryCatch(utils::unzip(caminho, list = TRUE), error = function(e) NULL)
  if (is.null(lista) || nrow(lista) == 0) erro_usuario("O arquivo .zip está vazio ou corrompido.")
  if (nrow(lista) > 20) erro_usuario("O arquivo .zip contém arquivos demais para ser um currículo Lattes.")
  xmls <- lista[grepl("\\.xml$", lista$Name, ignore.case = TRUE) & !grepl("/$", lista$Name), ]
  if (nrow(xmls) == 0) erro_usuario(paste("O .zip não contém um arquivo XML.", MSG_COMO_EXPORTAR))
  escolhido <- xmls[order(!grepl("curriculo\\.xml$", xmls$Name, ignore.case = TRUE)), ][1, ]
  if (escolhido$Length > limite_mb * 1024^2)
    erro_usuario("O XML dentro do .zip é grande demais para um currículo Lattes.")
  destino <- tempfile("lattes_")
  dir.create(destino, mode = "0700")
  # junkpaths = TRUE descarta diretórios do nome (impede "../" no caminho)
  utils::unzip(caminho, files = escolhido$Name, exdir = destino, junkpaths = TRUE)
  arq <- list.files(destino, full.names = TRUE)
  if (length(arq) != 1) { unlink(destino, recursive = TRUE); erro_usuario("Não foi possível extrair o XML do .zip.") }
  if (file.size(arq) > limite_mb * 1024^2) {
    unlink(destino, recursive = TRUE)
    erro_usuario("O XML dentro do .zip é grande demais para um currículo Lattes.")
  }
  list(arquivo = arq, pasta = destino)
}

#' Lê um currículo Lattes (.xml ou .zip) e devolve nome + artigos.
#' @param caminho caminho do arquivo no servidor (temporário)
#' @param nome_original nome do arquivo como enviado pelo usuário
ler_curriculo_lattes <- function(caminho, nome_original = basename(caminho),
                                 cfg = config_regras()) {
  lim <- cfg$upload
  if (!file.exists(caminho)) erro_usuario("Arquivo não recebido. Tente enviar novamente.")
  tam <- file.size(caminho)
  if (is.na(tam) || tam == 0) erro_usuario("O arquivo enviado está vazio.")
  if (tam > lim$tamanho_maximo_mb * 1024^2)
    erro_usuario(sprintf("O arquivo tem %.1f MB; o limite é %s MB.", tam / 1024^2, format(lim$tamanho_maximo_mb)))

  ext <- tolower(tools::file_ext(nome_original))
  formato <- detectar_formato(caminho)
  if (formato == "pdf")
    erro_usuario(paste("O arquivo enviado é um PDF. O PDF do Lattes não traz os dados de forma",
                       "estruturada (ISSN, ano e periódico) e não pode ser interpretado com",
                       "segurança.", MSG_COMO_EXPORTAR))
  if (formato == "rtf" || ext %in% c("rtf", "doc", "docx", "html", "htm"))
    erro_usuario(paste("Este formato não é suportado.", MSG_COMO_EXPORTAR))
  if (!ext %in% lim$extensoes || !formato %in% c("xml", "zip"))
    erro_usuario(paste("Envie o currículo em XML (.xml) ou o .zip exportado pelo Lattes.", MSG_COMO_EXPORTAR))

  arquivo_xml <- caminho
  if (formato == "zip") {
    ext_zip <- extrair_xml_do_zip(caminho, lim$tamanho_max_descompactado_mb)
    on.exit(unlink(ext_zip$pasta, recursive = TRUE), add = TRUE)
    arquivo_xml <- ext_zip$arquivo
  }

  # NONET: proíbe acesso à rede; sem NOENT/DTDLOAD: entidades externas não são
  # resolvidas (proteção contra XXE). Limites internos do libxml2 continuam ativos.
  doc <- tryCatch(
    xml2::read_xml(arquivo_xml, options = c("NONET", "NOBLANKS")),
    error = function(e) erro_usuario(paste(
      "Não foi possível ler o XML: o arquivo parece estar corrompido ou incompleto.",
      MSG_COMO_EXPORTAR)))

  raiz <- xml2::xml_root(doc)
  if (!identical(xml2::xml_name(raiz), "CURRICULO-VITAE"))
    erro_usuario(paste("O XML enviado não é um currículo Lattes (elemento CURRICULO-VITAE ausente).",
                       MSG_COMO_EXPORTAR))

  interpretar_curriculo(doc)
}

#' Interpreta um documento xml2 já carregado (separado para facilitar testes).
interpretar_curriculo <- function(doc) {
  raiz <- xml2::xml_root(doc)
  gerais <- xml2::xml_find_first(raiz, "./DADOS-GERAIS")
  nome <- xml2::xml_attr(gerais, "NOME-COMPLETO")
  if (is.na(nome) || !nzchar(trimws(nome))) nome <- "(nome não informado no currículo)"

  data_atual <- xml2::xml_attr(raiz, "DATA-ATUALIZACAO")
  data_atual <- if (!is.na(data_atual) && grepl("^\\d{8}$", data_atual))
    as.Date(data_atual, format = "%d%m%Y") else as.Date(NA)

  artigos <- rbind(
    extrair_artigos(raiz, ".//PRODUCAO-BIBLIOGRAFICA/ARTIGOS-PUBLICADOS/ARTIGO-PUBLICADO", "publicado"),
    extrair_artigos(raiz, ".//PRODUCAO-BIBLIOGRAFICA/ARTIGOS-ACEITOS-PARA-PUBLICACAO/ARTIGO-ACEITO-PARA-PUBLICACAO", "aceito")
  )
  artigos$id <- seq_len(nrow(artigos))
  artigos <- artigos[, c("id", setdiff(names(artigos), "id"))]

  list(nome = trimws(nome), data_atualizacao = data_atual, artigos = artigos)
}

extrair_artigos <- function(raiz, xpath, situacao) {
  nos <- xml2::xml_find_all(raiz, xpath)
  vazio <- data.frame(situacao = character(), titulo = character(), ano = integer(),
                      natureza = character(), periodico = character(),
                      issn_informado = character(), issn = character(), doi = character(),
                      volume = character(), paginas = character(), n_autores = integer(),
                      stringsAsFactors = FALSE)
  if (length(nos) == 0) return(vazio)
  b <- xml2::xml_find_first(nos, "./DADOS-BASICOS-DO-ARTIGO")
  d <- xml2::xml_find_first(nos, "./DETALHAMENTO-DO-ARTIGO")
  at <- function(n, a) { v <- xml2::xml_attr(n, a); v[!is.na(v)] <- trimws(v[!is.na(v)]); v[v %in% ""] <- NA; v }
  pag_i <- at(d, "PAGINA-INICIAL"); pag_f <- at(d, "PAGINA-FINAL")
  ano_txt <- at(b, "ANO-DO-ARTIGO")
  ano <- suppressWarnings(as.integer(ifelse(grepl("^\\d{4}$", ano_txt), ano_txt, NA)))
  data.frame(
    situacao = situacao,
    titulo = at(b, "TITULO-DO-ARTIGO"),
    ano = ano,
    natureza = toupper(at(b, "NATUREZA")),
    periodico = at(d, "TITULO-DO-PERIODICO-OU-REVISTA"),
    issn_informado = at(d, "ISSN"),
    issn = normalizar_issn(at(d, "ISSN")),
    doi = normalizar_doi(at(b, "DOI")),
    volume = at(d, "VOLUME"),
    paginas = ifelse(is.na(pag_i), NA, ifelse(is.na(pag_f), pag_i, paste0(pag_i, "-", pag_f))),
    n_autores = vapply(nos, function(n) length(xml2::xml_find_all(n, "./AUTORES")), integer(1)),
    stringsAsFactors = FALSE
  )
}

# =============================================================================
# utils.R — Funções utilitárias: texto, ISSN, datas e aritmética exata
# =============================================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# ----------------------------------------------------------------- texto -----

#' Normaliza títulos para comparação: minúsculas, sem acentos, sem pontuação,
#' "&" vira "and", remove artigo inicial "the" e espaços repetidos.
normalizar_texto <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- enc2utf8(x)
  y <- suppressWarnings(iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = ""))
  y[is.na(y)] <- x[is.na(y)]
  y <- tolower(y)
  y <- gsub("&", " and ", y, fixed = TRUE)
  y <- gsub("[^a-z0-9]+", " ", y)
  y <- gsub("^\\s*the\\s+", "", y)
  y <- gsub("\\s+", " ", y)
  trimws(y)
}

#' Similaridade entre dois títulos já normalizados (0 a 1): média entre o
#' índice de Jaccard das palavras e a similaridade de Levenshtein.
similaridade_titulos <- function(a, b) {
  a <- normalizar_texto(a); b <- normalizar_texto(b)
  vapply(seq_along(a), function(i) {
    if (!nzchar(a[i]) || !nzchar(b[i])) return(NA_real_)
    if (identical(a[i], b[i])) return(1)
    ta <- unique(strsplit(a[i], " ", fixed = TRUE)[[1]])
    tb <- unique(strsplit(b[i], " ", fixed = TRUE)[[1]])
    jac <- length(intersect(ta, tb)) / length(union(ta, tb))
    lev <- 1 - utils::adist(a[i], b[i])[1, 1] / max(nchar(a[i]), nchar(b[i]))
    (jac + lev) / 2
  }, numeric(1))
}

# ------------------------------------------------------------------ ISSN -----

#' Remove hífen/espaços e devolve o ISSN com 8 caracteres (ou NA).
normalizar_issn <- function(x) {
  x <- toupper(as.character(x))
  x[is.na(x)] <- ""
  x <- gsub("[^0-9X]", "", x)
  ifelse(grepl("^[0-9]{7}[0-9X]$", x), x, NA_character_)
}

#' Verifica o dígito verificador do ISSN (módulo 11, ISO 3297).
issn_valido <- function(x) {
  x <- normalizar_issn(x)
  vapply(x, function(s) {
    if (is.na(s)) return(FALSE)
    d <- as.integer(strsplit(substr(s, 1, 7), "")[[1]])
    resto <- sum(d * 8:2) %% 11
    dv <- (11 - resto) %% 11
    esperado <- if (dv == 10) "X" else as.character(dv)
    identical(substr(s, 8, 8), esperado)
  }, logical(1), USE.NAMES = FALSE)
}

formatar_issn <- function(x) {
  ifelse(is.na(x) | nchar(x) != 8, NA_character_,
         paste0(substr(x, 1, 4), "-", substr(x, 5, 8)))
}

#' Separa a coluna "Issn" do Scimago ("15461696, 10870156") em vetor.
separar_issns <- function(x) {
  partes <- strsplit(as.character(x), ",", fixed = TRUE)
  lapply(partes, function(p) {
    p <- normalizar_issn(trimws(p))
    unique(p[!is.na(p)])
  })
}

normalizar_doi <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[is.na(x)] <- ""
  x <- sub("^https?://(dx\\.)?doi\\.org/", "", x)
  x <- sub("^doi:\\s*", "", x)
  ifelse(grepl("^10\\.", x), x, NA_character_)
}

# ----------------------------------------------------------------- datas -----

#' Soma meses a uma data, ajustando para o último dia do mês quando preciso
#' (31/01 + 1 mês = 28/02 ou 29/02).
somar_meses <- function(data, meses) {
  data <- as.Date(data)
  lt <- as.POSIXlt(data)
  total <- lt$year * 12 + lt$mon + meses
  ano <- total %/% 12 + 1900
  mes <- total %% 12 + 1
  prox <- total + 1
  primeiro_prox <- as.Date(sprintf("%04d-%02d-01", prox %/% 12 + 1900, prox %% 12 + 1))
  ultimo <- as.integer(format(primeiro_prox - 1, "%d"))
  dia <- pmin(lt$mday, ultimo)
  as.Date(sprintf("%04d-%02d-%02d", ano, mes, dia))
}

#' Duração de um intervalo fechado [inicio, fim] em meses completos + dias.
duracao_meses_dias <- function(inicio, fim) {
  inicio <- as.Date(inicio); fim_excl <- as.Date(fim) + 1
  m <- (as.integer(format(fim_excl, "%Y")) - as.integer(format(inicio, "%Y"))) * 12 +
    (as.integer(format(fim_excl, "%m")) - as.integer(format(inicio, "%m")))
  while (m > 0 && somar_meses(inicio, m) > fim_excl) m <- m - 1
  dias <- as.integer(fim_excl - somar_meses(inicio, m))
  c(meses = as.integer(m), dias = dias)
}

#' Une intervalos de datas sobrepostos (e, se contiguos = TRUE, também os
#' encostados, como 30/06 e 01/07).
unir_intervalos <- function(inicio, fim, contiguos = TRUE) {
  if (length(inicio) == 0) return(data.frame(inicio = as.Date(character()), fim = as.Date(character())))
  o <- order(inicio)
  ini <- as.Date(inicio[o]); fi <- as.Date(fim[o])
  res_i <- ini[1]; res_f <- fi[1]; out_i <- c(); out_f <- c()
  for (k in seq_along(ini)[-1]) {
    if (ini[k] <= res_f + (if (contiguos) 1 else 0)) {
      res_f <- max(res_f, fi[k])
    } else {
      out_i <- c(out_i, res_i); out_f <- c(out_f, res_f)
      res_i <- ini[k]; res_f <- fi[k]
    }
  }
  out_i <- c(out_i, res_i); out_f <- c(out_f, res_f)
  data.frame(inicio = as.Date(out_i, origin = "1970-01-01"),
             fim = as.Date(out_f, origin = "1970-01-01"))
}

formatar_data <- function(d) ifelse(is.na(d), "—", format(as.Date(d), "%d/%m/%Y"))

#' "2 anos, 6 meses e 3 dias"
formatar_duracao <- function(meses, dias = 0L) {
  anos <- meses %/% 12; m <- meses %% 12
  partes <- c(
    if (anos > 0) paste(anos, if (anos == 1) "ano" else "anos"),
    if (m > 0) paste(m, if (m == 1) "mês" else "meses"),
    if (dias > 0) paste(dias, if (dias == 1) "dia" else "dias")
  )
  if (length(partes) == 0) return("nenhuma")
  if (length(partes) == 1) return(partes)
  paste(paste(partes[-length(partes)], collapse = ", "), "e", partes[length(partes)])
}

formatar_numero <- function(x, digitos = 4) {
  formatC(x, format = "f", digits = digitos, decimal.mark = ",")
}

#' Trunca (não arredonda) para exibição: o valor mostrado nunca é maior que o
#' valor real, evitando que 1,24996 apareça como "1,2500".
truncar <- function(x, digitos = 4) floor(x * 10^digitos + 1e-9) / 10^digitos

# ------------------------------------------------- aritmética exata (frações)
# Os percentis são frações a/N com N < 10.000. Somar frações em ponto
# flutuante pode produzir 1,2499999999 quando o valor exato é 1,25 — o que
# inverteria o resultado do credenciamento. Por isso a decisão final usa
# aritmética racional exata, com inteiros grandes implementados em base 10^7.

.BASE <- 1e7

big_de_num <- function(x) {
  stopifnot(length(x) == 1, x >= 0, x == floor(x), x < 2^53)
  if (x == 0) return(0)
  d <- c()
  while (x > 0) { d <- c(d, x %% .BASE); x <- (x - x %% .BASE) / .BASE }
  d
}

big_normalizar <- function(d) {
  carry <- 0
  for (i in seq_along(d)) {
    v <- d[i] + carry
    d[i] <- v %% .BASE
    carry <- (v - d[i]) / .BASE
  }
  while (carry > 0) { d <- c(d, carry %% .BASE); carry <- (carry - carry %% .BASE) / .BASE }
  while (length(d) > 1 && d[length(d)] == 0) d <- d[-length(d)]
  d
}

big_mul_pequeno <- function(d, k) {
  stopifnot(k >= 0, k < 2^20, k == floor(k))
  big_normalizar(d * k)
}

big_somar <- function(a, b) {
  n <- max(length(a), length(b))
  a <- c(a, rep(0, n - length(a))); b <- c(b, rep(0, n - length(b)))
  big_normalizar(a + b)
}

big_comparar <- function(a, b) {
  a <- big_normalizar(a); b <- big_normalizar(b)
  if (length(a) != length(b)) return(sign(length(a) - length(b)))
  for (i in rev(seq_along(a))) if (a[i] != b[i]) return(sign(a[i] - b[i]))
  0
}

mdc <- function(a, b) { while (b != 0) { t <- b; b <- a %% b; a <- t }; a }
mmc <- function(a, b) a / mdc(a, b) * b

#' Compara exatamente sum(num/den) com alvo_num/alvo_den.
#' Retorna -1 (menor), 0 (igual) ou 1 (maior).
comparar_soma_fracoes <- function(num, den, alvo_num, alvo_den) {
  stopifnot(length(num) == length(den))
  if (length(num) == 0) return(if (alvo_num == 0) 0 else -1)
  L <- Reduce(mmc, as.numeric(den))
  stopifnot(L < 2^53)
  # soma = (sum num_i * L/den_i) / L ; compara  soma * alvo_den  vs  alvo_num * L
  esquerda <- 0
  for (i in seq_along(num)) {
    termo <- big_mul_pequeno(big_de_num(L / den[i]), num[i])
    esquerda <- big_somar(esquerda, termo)
  }
  esquerda <- big_mul_pequeno(esquerda, alvo_den)
  direita <- big_mul_pequeno(big_de_num(L), alvo_num)
  big_comparar(esquerda, direita)
}

#' Compara frações a/b >= c/d exatamente (inteiros pequenos).
fracao_maior_igual <- function(a, b, c, d) a * d >= c * b

#' Partes dos intervalos A que NÃO estão cobertas pelos intervalos B
#' (datas inclusivas). Usado para não contar duas vezes o mesmo período.
subtrair_intervalos <- function(a_ini, a_fim, b_ini, b_fim) {
  vazio <- data.frame(inicio = as.Date(character()), fim = as.Date(character()))
  if (!length(a_ini)) return(vazio)
  A <- unir_intervalos(a_ini, a_fim)
  if (!length(b_ini)) return(A)
  B <- unir_intervalos(b_ini, b_fim)
  out_i <- as.Date(character()); out_f <- as.Date(character())
  for (k in seq_len(nrow(A))) {
    pedacos_i <- A$inicio[k]; pedacos_f <- A$fim[k]
    for (j in seq_len(nrow(B))) {
      ni <- as.Date(character()); nf <- as.Date(character())
      for (p in seq_along(pedacos_i)) {
        pi_ <- pedacos_i[p]; pf <- pedacos_f[p]
        if (B$fim[j] < pi_ || B$inicio[j] > pf) { ni <- c(ni, pi_); nf <- c(nf, pf); next }
        if (B$inicio[j] > pi_) { ni <- c(ni, pi_); nf <- c(nf, B$inicio[j] - 1) }
        if (B$fim[j] < pf) { ni <- c(ni, B$fim[j] + 1); nf <- c(nf, pf) }
      }
      pedacos_i <- ni; pedacos_f <- nf
    }
    out_i <- c(out_i, pedacos_i); out_f <- c(out_f, pedacos_f)
  }
  data.frame(inicio = as.Date(out_i, origin = "1970-01-01"), fim = as.Date(out_f, origin = "1970-01-01"))
}

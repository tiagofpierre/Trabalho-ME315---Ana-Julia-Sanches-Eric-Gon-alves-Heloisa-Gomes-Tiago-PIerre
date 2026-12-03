# =============================================================================
#  ENTREGA.R — faz toda a entrega com um comando só
# -----------------------------------------------------------------------------
#  Como usar:
#    1. Abra o projeto com duplo clique em  ppge-credenciamento.Rproj
#    2. No Console do RStudio, digite:      source("ENTREGA.R")
#    3. Escolha uma opção do menu (para fazer tudo, escolha 5)
#
#  O script instala os pacotes, confere o banco, roda os testes, publica o app
#  no shinyapps.io e envia o projeto para o GitHub. Ele só pede o que depende
#  das contas de vocês (token do shinyapps.io e do GitHub).
# =============================================================================

local({

  NOME_APP  <- "credenciamento-ppge"
  TITULO    <- "Credenciamento Docente PPGE"
  ARQS_APP  <- c("app.R", "R", "www", "exemplos", "data/sjr.sqlite")
  PACOTES   <- c("shiny", "bslib", "DT", "DBI", "RSQLite", "xml2", "jsonlite", "htmltools",
                 "testthat", "rsconnect", "usethis", "gert", "gitcreds", "gh")

  # ------------------------------------------------------------- utilidades
  `%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
  titulo <- function(txt) cat("\n", strrep("=", 70), "\n  ", txt, "\n", strrep("=", 70), "\n", sep = "")
  ok     <- function(...) cat("  [OK] ", ..., "\n", sep = "")
  info   <- function(...) cat("  ", ..., "\n", sep = "")
  falha  <- function(...) stop(paste0("\n\n  [PROBLEMA] ", ..., "\n"), call. = FALSE)
  perguntar <- function(txt, padrao = "") {
    if (!interactive()) return(padrao)
    r <- trimws(readline(paste0("  ", txt, " ")))
    if (nzchar(r)) r else padrao
  }
  sim <- function(txt) tolower(substr(perguntar(paste(txt, "(s/n)"), "s"), 1, 1)) %in% c("s", "y")
  segredo <- function(txt) {
    if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
      return(rstudioapi::askForPassword(txt))
    perguntar(txt)
  }
  atualizar_readme <- function(rotulo, valor) {
    if (!file.exists("README.md")) return(invisible())
    linhas <- readLines("README.md", encoding = "UTF-8", warn = FALSE)
    i <- grep(paste0("^- \\*\\*", rotulo, ":\\*\\*"), linhas)
    if (length(i)) {
      linhas[i[1]] <- paste0("- **", rotulo, ":** ", valor)
      writeLines(linhas, "README.md", useBytes = TRUE)
    }
  }

  # ------------------------------------------------------------- verificações
  if (!file.exists("app.R") || !dir.exists("R")) {
    falha("Este script precisa ser executado dentro do projeto.\n",
          "  Feche o RStudio e abra o projeto com duplo clique em ppge-credenciamento.Rproj.")
  }
  if (getRversion() < "4.2.0") falha("Instale o R 4.2 ou mais novo (https://cran.r-project.org).")
  if (is.null(getOption("repos")) || getOption("repos")[["CRAN"]] %in% c("@CRAN@", ""))
    options(repos = c(CRAN = "https://cloud.r-project.org"))

  # =========================================================== 1. PREPARAR
  preparar <- function() {
    titulo("1. Preparar: pacotes, banco de dados e testes")
    faltando <- PACOTES[!vapply(PACOTES, requireNamespace, logical(1), quietly = TRUE)]
    if (length(faltando)) {
      info("Instalando pacotes (só na primeira vez; pode levar alguns minutos): ", paste(faltando, collapse = ", "))
      utils::install.packages(faltando)
      ainda <- faltando[!vapply(faltando, requireNamespace, logical(1), quietly = TRUE)]
      if (length(ainda)) falha("Não foi possível instalar: ", paste(ainda, collapse = ", "),
                               ". Verifique a internet e rode de novo.")
    }
    ok("Pacotes instalados.")

    if (!file.exists(file.path("data", "sjr.sqlite"))) {
      info("Banco de dados não encontrado. Construindo a partir de data-raw/sjr (cerca de 30 segundos)...")
      source(file.path("scripts", "construir_banco.R"), local = new.env(), encoding = "UTF-8")
    }
    ok("Banco de dados: data/sjr.sqlite (", round(file.size(file.path("data", "sjr.sqlite")) / 1024^2), " MB).")

    info("Rodando os testes automatizados (menos de 1 minuto)...")
    res <- as.data.frame(testthat::test_dir(file.path("tests", "testthat"), reporter = "silent",
                                            stop_on_failure = FALSE))
    falhas <- sum(res$failed) + sum(res$error)
    if (falhas > 0) {
      print(res[res$failed > 0 | res$error, c("file", "test")], row.names = FALSE)
      falha(falhas, " teste(s) falharam (lista acima). Não publique antes de resolver.")
    }
    ok("Testes: ", sum(res$nb), " verificações, 0 falhas.")
    invisible(TRUE)
  }

  # ======================================================== 2. ABRIR O APP
  abrir_app <- function() {
    titulo("2. Abrir o aplicativo no seu computador")
    info("O app vai abrir no navegador. Teste os exemplos (veja o passo a passo no README).")
    info("Para FECHAR o app, clique no botão vermelho STOP do Console (ou aperte Esc).")
    info("Depois, para voltar ao menu, digite de novo:  source(\"ENTREGA.R\")")
    shiny::runApp(".", launch.browser = TRUE)
  }

  # ========================================================== 3. PUBLICAR
  publicar <- function() {
    titulo("3. Publicar o aplicativo na internet (shinyapps.io)")
    contas <- tryCatch(rsconnect::accounts(), error = function(e) NULL)
    contas <- if (!is.null(contas) && nrow(contas)) contas[contas$server == "shinyapps.io", , drop = FALSE] else NULL
    if (is.null(contas) || !nrow(contas)) {
      info("Primeira publicação neste computador. Faça assim:")
      info("  a) Crie uma conta gratuita em https://www.shinyapps.io (pode entrar com o GitHub).")
      info("  b) No site, clique no seu nome > Tokens > Show > Copy to clipboard.")
      info("  c) Cole aqui embaixo o comando copiado (começa com rsconnect::setAccountInfo) e aperte Enter.")
      if (interactive()) utils::browseURL("https://www.shinyapps.io/admin/#/tokens")
      cmd <- perguntar("Comando copiado:")
      pega <- function(campo) {
        m <- regmatches(cmd, regexec(paste0(campo, "\\s*=\\s*['\"]([^'\"]+)['\"]"), cmd))[[1]]
        if (length(m) == 2) m[2] else ""
      }
      nome <- pega("name"); token <- pega("token"); secret <- pega("secret")
      if (!nzchar(nome))   nome   <- perguntar("Nome da conta no shinyapps.io:")
      if (!nzchar(token))  token  <- perguntar("Token:")
      if (!nzchar(secret)) secret <- segredo("Secret (Segredo):")
      if (!nzchar(nome) || !nzchar(token) || !nzchar(secret)) falha("Dados da conta incompletos. Rode de novo e cole o comando inteiro.")
      rsconnect::setAccountInfo(name = nome, token = token, secret = secret)
      ok("Conta ", nome, " configurada neste computador (o token fica só aqui, não vai para o GitHub).")
    } else nome <- contas$name[1]

    if (!sim(sprintf("Publicar agora em https://%s.shinyapps.io/%s/ ?", nome, NOME_APP))) return(invisible(NULL))
    info("Enviando o app (alguns minutos na primeira vez)...")
    rsconnect::deployApp(appDir = ".", appName = NOME_APP, appTitle = TITULO, appFiles = ARQS_APP,
                         account = nome, server = "shinyapps.io", forceUpdate = TRUE,
                         launch.browser = interactive())
    url <- sprintf("https://%s.shinyapps.io/%s/", nome, NOME_APP)
    atualizar_readme("Aplicativo publicado", url)
    ok("App publicado: ", url)
    info("Dica: no painel do shinyapps.io > Applications > ", NOME_APP, " > Settings, mude o")
    info("'Instance Idle Timeout' para 5 minutos para economizar as 25 horas mensais grátis.")
    invisible(url)
  }

  # =========================================================== 4. GITHUB
  enviar_github <- function() {
    titulo("4. Enviar o projeto para o GitHub")
    options(usethis.protocol = "https")

    # quem está enviando (aparece no histórico do repositório)
    cfg <- tryCatch(gert::git_config_global(), error = function(e) data.frame(name = character(), value = character()))
    if (!"user.name" %in% cfg$name)
      gert::git_config_global_set("user.name", perguntar("Seu nome (para o histórico do Git):", "Grupo PPGE"))
    if (!"user.email" %in% cfg$name)
      gert::git_config_global_set("user.email", perguntar("Seu e-mail do GitHub:", "grupo@exemplo.com"))

    # token de acesso ao GitHub
    tem_token <- !inherits(tryCatch(gitcreds::gitcreds_get(), error = function(e) e), "error")
    if (!tem_token) {
      info("É preciso um token do GitHub (só na primeira vez). Faça assim:")
      info("  a) Vai abrir uma página do GitHub. Entre na sua conta, role até o fim e clique em 'Generate token'.")
      info("  b) Copie o token gerado (começa com ghp_).")
      info("  c) Volte aqui; quando aparecer '? Enter password or token:', cole o token e aperte Enter.")
      if (interactive()) usethis::create_github_token(description = NOME_APP)
      gitcreds::gitcreds_set()
    }
    login <- tryCatch(gh::gh_whoami()$login, error = function(e) NULL)
    if (is.null(login)) falha("O GitHub não aceitou o token. Rode gitcreds::gitcreds_set() e cole um token novo.")
    ok("Conectado ao GitHub como ", login, ".")

    url_repo <- sprintf("https://github.com/%s/%s", login, basename(normalizePath(".")))
    atualizar_readme("Repositório", url_repo)

    # repositório local: cria (se preciso) e registra a versão atual
    if (!dir.exists(".git")) gert::git_init(".")
    gert::git_add(".")
    if (nrow(gert::git_status(staged = TRUE)))
      gert::git_commit(paste("Atualização do sistema de credenciamento -", format(Sys.time(), "%d/%m/%Y %H:%M")))

    remotos <- gert::git_remote_list()
    if (!"origin" %in% remotos$name) {
      if (!sim(sprintf("Criar o repositório PÚBLICO %s e enviar os arquivos (cerca de 190 MB)?", url_repo))) return(invisible(NULL))
      info("Criando o repositório e enviando (pode levar alguns minutos)...")
      usethis::use_github(private = FALSE)
    } else {
      info("Enviando as alterações para ", remotos$url[remotos$name == "origin"], " ...")
      gert::git_push()
    }
    ok("Projeto no GitHub: ", url_repo)
    invisible(url_repo)
  }

  # ============================================================== MENU
  repeat {
    titulo("ENTREGA — Sistema de Credenciamento Docente PPGE")
    # (fora do RStudio, a opção pode vir da variável ENTREGA_OPCAO, para automação)
    op <- if (!interactive()) as.integer(Sys.getenv("ENTREGA_OPCAO", "1")) else utils::menu(c(
      "Preparar e conferir (pacotes, banco de dados e testes)",
      "Abrir o aplicativo no meu computador",
      "Publicar o aplicativo na internet (shinyapps.io)",
      "Enviar o projeto para o GitHub",
      "Fazer TUDO em sequência (1, 3 e 4)"), title = "O que você quer fazer? (0 para sair)")
    if (op == 0) { info("Até mais!"); break }
    if (op == 1) preparar()
    if (op == 2) abrir_app()
    if (op == 3) { preparar(); publicar() }
    if (op == 4) enviar_github()
    if (op == 5) {
      preparar(); url_app <- publicar(); url_repo <- enviar_github()
      titulo("PRONTO! Entregáveis")
      info("App:         ", url_app %||% "(não publicado)")
      info("Repositório: ", url_repo %||% "(não enviado)")
      info("Confira os dois links numa janela anônima do navegador antes de entregar.")
      break
    }
    if (!interactive()) break
  }
})

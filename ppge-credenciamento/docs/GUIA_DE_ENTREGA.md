# Guia de entrega

**Os dois entregáveis:**
1. o link do **repositório no GitHub**;
2. o link do **aplicativo publicado**.

Tudo é feito por um único script, o `ENTREGA.R`. Você não precisa digitar outros comandos.

---

## Uma única vez: instalar o R e o RStudio

1. **R:** <https://cran.r-project.org> → escolha seu sistema → instale a versão mais recente.
2. **RStudio Desktop:** <https://posit.co/download/rstudio-desktop/> → instale.

## Passo 1 — Descompactar o projeto

Baixe `ppge-credenciamento.zip` e descompacte (Windows: botão direito → **Extrair tudo**). Use a pasta descompactada inteira e não misture com versões antigas.

## Passo 2 — Abrir o projeto

Na pasta, dê **duplo clique em `ppge-credenciamento.Rproj`**. O RStudio abre.

## Passo 3 — Rodar a entrega

No painel **Console** do RStudio, digite e aperte Enter:

```r
source("ENTREGA.R")
```

Aparece um menu. Digite **5** ("Fazer TUDO") e aperte Enter. O script faz, na ordem:

| Etapa | O que o script faz sozinho | O que você faz |
|---|---|---|
| Preparar | Instala os pacotes, confere o banco de dados e roda os 344 testes. | Só esperar. Na primeira vez leva alguns minutos. |
| Publicar | Publica o app no shinyapps.io e mostra o link. | **Na primeira vez:** crie uma conta grátis em <https://www.shinyapps.io> (a página abre sozinha). Lá, clique no seu nome → **Tokens** → **Show** → **Copy to clipboard**. Volte ao RStudio, cole no Console e aperte Enter. Depois, confirme com **s**. |
| GitHub | Cria o repositório público, envia todos os arquivos e mostra o link. | **Na primeira vez:** informe seu nome e o e-mail do GitHub. Vai abrir uma página do GitHub: role até o fim, clique em **Generate token** e copie o token (começa com `ghp_`). Volte ao RStudio e cole quando aparecer `Enter password or token`. Depois, confirme com **s**. |

No final aparece:

```
PRONTO! Entregáveis
App:         https://SUA_CONTA.shinyapps.io/credenciamento-ppge/
Repositório: https://github.com/SEU_USUARIO/ppge-credenciamento
```

Os dois links também ficam gravados no `README.md`, que vai junto para o GitHub.

> Se você ainda não tem conta no GitHub, crie uma grátis em <https://github.com> antes do Passo 3.
> Os tokens ficam só no seu computador e **nunca** vão para o GitHub.

## Passo 4 — Conferir

1. Abra os dois links numa **janela anônima** do navegador (`Ctrl+Shift+N`) ou no celular.
2. No app, a primeira abertura pode levar até 1 minuto. Clique em **Experimentar com um currículo de exemplo** → **Continuar** → **Calcular resultado**. O esperado é **"Atende"**, com **4,1620** pontos.
3. No GitHub, a página deve mostrar o README e as pastas do projeto.
4. **Economize horas do plano grátis:** no painel do shinyapps.io → Applications → `credenciamento-ppge` → Settings → *Instance Idle Timeout* = 5 minutos.

---

## Outras opções do menu

- **2 — Abrir o aplicativo no meu computador:** para testar antes de publicar. Para fechar, clique no botão vermelho **Stop** do Console.
- **3 — Publicar:** depois de qualquer mudança no código, republica o app.
- **4 — GitHub:** depois de qualquer mudança, envia as alterações.

## Testar com um Lattes real (só com autorização)

Use o seu próprio currículo, ou o de quem autorizou por escrito. No Lattes: **Atualizar currículo** → ícone **Exportar** → **XML**. No app, envie o `.zip` baixado. Não salve currículos reais dentro da pasta do projeto e apague o arquivo depois.

## Se algo der errado

| Mensagem | O que fazer |
|---|---|
| "Este script precisa ser executado dentro do projeto" | Feche o RStudio e abra pelo `ppge-credenciamento.Rproj`. |
| "Não foi possível instalar…" | Verifique a internet e rode `source("ENTREGA.R")` de novo. |
| "teste(s) falharam" | Não publique. Copie a lista que apareceu e peça ajuda. |
| Erro na publicação do shinyapps.io | Rode de novo e escolha **3**. Se disser que há 5 apps, arquive um app antigo no painel. |
| "O GitHub não aceitou o token" | No Console, rode `gitcreds::gitcreds_set()`, cole um token novo e escolha **4** no menu. |
| "Repository already exists" no GitHub | Já existe um repositório `ppge-credenciamento` na sua conta. Apague-o no GitHub (Settings → Delete) ou renomeie a pasta do projeto antes de escolher **4**. |

## O que apresentar ao professor

1. **Demonstração:**
   - exemplo que atende (Ana, 4,1620);
   - exemplo que não atende (Bruno, 0,0000);
   - adicionar uma licença-parentalidade em 2023 (Bruno passa a atender, 3,9490);
   - adicionar outra em 2020: ela entra por estar no período já ampliado (**cascata**), e o período vira 2018–2025;
   - adicionar uma licença médica **dentro** da licença-parentalidade: ela não soma, porque licenças no mesmo período contam uma vez.
2. **Como a nota é calculada:** em cada artigo aparece o "SJR por ano", e a nota é o maior valor do período.
3. **Regras:** aba "Regras e metodologia", com as etiquetas "CONFIRMADO PELO PROFESSOR".
4. **Dados e testes:** o README mostra a estrutura do banco; a opção 1 do menu mostra os testes passando.

A documentação já está no repositório: `README.md`, `docs/PENDENCIAS.md`, `docs/DADOS.md` e `docs/ANALISE_SJR_PERCENTIL.md`. **Preencha no README** os nomes dos integrantes (seção "Equipe e links") e escolha a opção **4** para enviar.

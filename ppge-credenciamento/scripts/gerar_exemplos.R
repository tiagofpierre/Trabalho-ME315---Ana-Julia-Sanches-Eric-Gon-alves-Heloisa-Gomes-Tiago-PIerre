#!/usr/bin/env Rscript
# =============================================================================
# Gera currículos Lattes FICTÍCIOS em exemplos/ para demonstração e testes.
# Os periódicos são reais (constam no SJR); pesquisadores e artigos são
# inventados. Uso: Rscript scripts/gerar_exemplos.R
# =============================================================================
if (!isTRUE(l10n_info()$`UTF-8`)) invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "C.UTF-8")))
source(file.path("R", "utils.R"), encoding = "UTF-8")
source(file.path("tests", "testthat", "helper-lattes.R"), encoding = "UTF-8")
dir.create("exemplos", showWarnings = FALSE)

art <- function(...) data.frame(..., stringsAsFactors = FALSE)

# ---------------------------------------------------------------------------
# Exemplo 1 — atende aos critérios e exercita todos os tipos de situação
# ---------------------------------------------------------------------------
a1 <- rbind(
  art(titulo = "Otimização multiobjetivo de microrredes híbridas com armazenamento", ano = 2023,
      periodico = "Applied Energy", issn = "0306-2619", doi = "10.0000/exemplo.2023.001", natureza = "COMPLETO"),
  art(titulo = "Modelos de regressão beta para dados de eficiência industrial", ano = 2024,
      periodico = "Journal of Applied Statistics", issn = "02664763", doi = "10.0000/exemplo.2024.002", natureza = "COMPLETO"),
  art(titulo = "Caracterização microestrutural de ligas de alumínio recicladas", ano = 2022,
      periodico = "Materials Research", issn = "1516-1439", doi = "", natureza = "COMPLETO"),
  art(titulo = "Programação inteira para escalonamento de turnos hospitalares", ano = 2025,
      periodico = "Pesquisa Operacional", issn = "0101-7438", doi = "", natureza = "COMPLETO"),
  art(titulo = "Remoção de nutrientes em wetlands construídos de fluxo vertical", ano = 2024,
      periodico = "Engenharia Sanitária e Ambiental", issn = "1413-4152", doi = "", natureza = "COMPLETO"),
  art(titulo = "Indicadores de desempenho em cadeias de suprimento enxutas", ano = 2019,
      periodico = "Gestão & Produção", issn = "0104-530X", doi = "", natureza = "COMPLETO"),
  art(titulo = "Otimização multiobjetivo de microrredes híbridas com armazenamento", ano = 2023,
      periodico = "Applied Energy", issn = "03062619", doi = "https://doi.org/10.0000/exemplo.2023.001", natureza = "COMPLETO"),
  art(titulo = "Detecção de falhas em redes elétricas inteligentes (resumo)", ano = 2023,
      periodico = "IEEE Access", issn = "2169-3536", doi = "", natureza = "RESUMO"),
  art(titulo = "Cinética de secagem de biomassa em leito fluidizado", ano = 2023,
      periodico = "Brazilian Journal of Chemical Engineering", issn = "0104-6633", doi = "", natureza = "COMPLETO"),
  art(titulo = "Uma abordagem didática para elementos finitos", ano = 2024,
      periodico = "Revista Fictícia de Engenharia Aplicada", issn = "1234-5679", doi = "", natureza = "COMPLETO"),
  art(titulo = "Aprendizado profundo para inspeção visual de soldas", ano = 2023,
      periodico = "Lecture Notes in Computer Science", issn = "0302-9743", doi = "", natureza = "COMPLETO")
)
aceitos1 <- art(titulo = "Previsão de geração eólica com redes neurais", ano = 2026,
                periodico = "Renewable Energy", issn = "0960-1481", doi = "", natureza = "COMPLETO")
gerar_xml_lattes("Ana Beatriz Exemplo de Souza", a1, file.path("exemplos", "lattes_exemplo_atende.xml"),
                 aceitos = aceitos1)

# ---------------------------------------------------------------------------
# Exemplo 2 — não atende no período padrão; atende com licença-parentalidade
# (os melhores artigos são de 2020 e 2021, fora dos 4 anos padrão)
# ---------------------------------------------------------------------------
a2 <- rbind(
  art(titulo = "Avaliação do ciclo de vida de concretos com agregados reciclados", ano = 2020,
      periodico = "Journal of Cleaner Production", issn = "0959-6526", doi = "", natureza = "COMPLETO"),
  art(titulo = "Heurísticas para roteamento de veículos elétricos", ano = 2021,
      periodico = "Computers and Industrial Engineering", issn = "0360-8352", doi = "", natureza = "COMPLETO"),
  art(titulo = "Estabilidade de taludes em mineração a céu aberto", ano = 2023,
      periodico = "REM - International Engineering Journal", issn = "2448-167X", doi = "", natureza = "COMPLETO"),
  art(titulo = "Tratamento anaeróbio de efluentes de laticínios", ano = 2024,
      periodico = "Engenharia Sanitária e Ambiental", issn = "1413-4152", doi = "", natureza = "COMPLETO"),
  art(titulo = "Ensaios de abrasão em aços para britadores", ano = 2022,
      periodico = "Revista Escola de Minas", issn = "0370-4467", doi = "", natureza = "COMPLETO"),
  art(titulo = "Gestão visual em linhas de montagem: um estudo de caso", ano = 2025,
      periodico = "Gestão & Produção", issn = "0104-530X", doi = "", natureza = "COMPLETO")
)
gerar_xml_lattes("Bruno Henrique Exemplo Lima", a2, file.path("exemplos", "lattes_exemplo_licenca.xml"))

# Versão compactada, como o Lattes entrega
old <- setwd("exemplos")
file.copy("lattes_exemplo_atende.xml", "curriculo.xml", overwrite = TRUE)
utils::zip("lattes_exemplo_atende.zip", "curriculo.xml", flags = "-q9X")
file.remove("curriculo.xml")
setwd(old)
cat("Exemplos gerados em exemplos/\n")

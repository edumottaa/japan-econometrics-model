# Contribuicoes ao crescimento do PIB real por componente da demanda (pp, ano-calendario).
# Dados do slide "The consumer has added almost nothing for a decade". Rodar da raiz do projeto.
library(tidyverse)
library(rvest)
library(writexl)
saida <- "src/chat gpt/contribuicoes PIB/resultados"
dir.create(saida, recursive = TRUE, showWarnings = FALSE)

# 1. Cabinet Office (ESRI): localizar a divulgacao mais recente do PIB (mesma rotina de "3- data_collection PIB.R")
# Link exato: https://www.esri.cao.go.jp/en/sna/sokuhou/sokuhou_top.html
pagina_pib <- "https://www.esri.cao.go.jp/en/sna/sokuhou/sokuhou_top.html"
url_divulgacao <- read_html(pagina_pib) |> html_elements("a") |>
  keep(~ str_detect(html_text2(.x), "Time series table")) |>
  map_chr(~ html_attr(.x, "href")) |>
  xml2::url_absolute(pagina_pib)
stopifnot(length(url_divulgacao) == 1L)

# 2. Tabela "Real, Calendar Year (Contributions to Annual Percent Change in GDP)" (kiyo-jcy)
# Link exato (QE Jul-Set/2026, 1a preliminar):
# https://www.esri.cao.go.jp/jp/sna/data/data_list/sokuhou/files/2026/qe263/tables/kiyo-jcy2631.csv
url_kiyo <- read_html(url_divulgacao) |> html_elements("a") |> html_attr("href") |>
  keep(~ !is.na(.x) && str_detect(.x, "/kiyo-jcy[0-9]+[.]csv$")) |>
  unique() |>
  xml2::url_absolute(url_divulgacao)
stopifnot(length(url_kiyo) == 1L)

kiyo <- read_csv(url_kiyo, col_names = FALSE, locale = locale(encoding = "CP932"),
                 col_types = cols(.default = col_character())) |>
  filter(str_detect(X1, "^[0-9]{4}/1-12")) |>
  transmute(ano = as.integer(str_sub(X1, 1, 4)), across(X2:X25, as.numeric))

# 3. Componentes do grafico (colunas da tabela do ESRI)
contrib <- kiyo |>
  transmute(ano,
            pib_real    = X2,              # PIB real, variacao anual (%)
            consumo     = X3,              # C: consumo privado
            investimento = X6 + X7 + X8,   # I: residencial + empresas + estoques privados
            governo     = X25,             # G: demanda publica (consumo + investimento + estoques)
            exportacoes_liquidas = X12) |> # NX: exportacoes liquidas
  filter(ano >= 2000)
stopifnot(min(contrib$ano) == 2000, all(is.finite(as.matrix(contrib))))

media_consumo <- contrib |> filter(between(ano, 2014, 2025)) |> summarise(consumo_medio_2014_25 = mean(consumo))

write_xlsx(list(contribuicoes = contrib, media_2014_25 = media_consumo,
                fonte = tibble(fonte = "Cabinet Office (ESRI) - Quarterly Estimates of GDP",
                               tabela = "Real, Calendar Year (Contributions to Annual Percent Change in GDP)",
                               arquivo = url_kiyo, coleta = as.character(Sys.Date()))),
           file.path(saida, "contribuicoes PIB.xlsx"))
message("ESRI: ", basename(url_kiyo), " | ", min(contrib$ano), " a ", max(contrib$ano))
print(contrib, n = Inf)
print(media_consumo)

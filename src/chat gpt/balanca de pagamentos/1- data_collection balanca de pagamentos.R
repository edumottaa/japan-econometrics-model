# Renda primaria x balanca de bens (¥ tri, soma trimestral) e Treasuries detidos pelo Japao.
# Confere o slide "A creditor country with a debtor government". Rodar da raiz do projeto.
library(tidyverse)
library(fredr)
library(jsonlite)
library(writexl)
if (file.exists(".Renviron")) readRenviron(".Renviron")
saida <- "src/chat gpt/balanca de pagamentos/resultados"
dir.create(saida, recursive = TRUE, showWarnings = FALSE)

# 1. BoJ/MoF: balanca de pagamentos (BPM6), mensal, sem ajuste sazonal, em 100 milhoes de ienes
# Fonte: BoJ Time-Series Data Search API, base BP01 - https://www.stat-search.boj.or.jp/
series_bp <- c(
  renda_primaria = "BPBP6JYNPIN",  # Renda primaria, saldo
  balanca_bens   = "BPBP6JYNTB"    # Bens, saldo
)
# Link exato: https://www.stat-search.boj.or.jp/api/v1/getDataCode?format=json&lang=en&db=BP01&code=BPBP6JYNPIN,BPBP6JYNTB&startDate=201001
boj_bp <- fromJSON(paste0(
  "https://www.stat-search.boj.or.jp/api/v1/getDataCode?format=json&lang=en",
  "&db=BP01&code=", paste(series_bp, collapse = ","), "&startDate=201001"))

bp_mensal <- map_dfr(seq_along(series_bp), ~ tibble(
  serie = names(series_bp)[match(boj_bp$RESULTSET$SERIES_CODE[.x], series_bp)],
  date  = ym(boj_bp$RESULTSET$VALUES$SURVEY_DATES[[.x]]),
  valor = as.numeric(boj_bp$RESULTSET$VALUES$VALUES[[.x]]) / 1e4)) |>  # -> ¥ trilhoes
  pivot_wider(names_from = serie, values_from = valor)

# Soma trimestral, apenas trimestres completos (como no grafico do slide)
bp_trimestral <- bp_mensal |>
  group_by(date = floor_date(date, "quarter")) |>
  summarise(across(c(renda_primaria, balanca_bens), sum), meses = n()) |>
  filter(meses == 3) |> select(-meses)
stopifnot(min(bp_mensal$date) == as.Date("2010-01-01"),
          all(is.finite(as.matrix(select(bp_trimestral, -date)))))

# 2. FRED: Treasuries (curto + longo prazo) detidos por estrangeiros, fim de mes
# FRED em US$ milhoes -> US$ bilhoes. Fonte original: US Treasury TIC (SLT), igual a TIC Table 5
fredr_set_key(Sys.getenv("FRED_API_KEY"))
series_tic <- c(
  japao       = "FORTREASPOS42609",  # Japao
  reino_unido = "FORTREASPOS13005",  # Reino Unido (2o maior detentor)
  china       = "FORTREASPOS41408"   # China continental
)
# Links exatos: https://fred.stlouisfed.org/series/FORTREASPOS42609
#               https://fred.stlouisfed.org/series/FORTREASPOS13005
#               https://fred.stlouisfed.org/series/FORTREASPOS41408
tic <- map_dfr(series_tic, ~ fredr(.x, observation_start = as.Date("2020-01-01"))) |>
  transmute(date, pais = names(series_tic)[match(series_id, series_tic)], us_bi = value / 1e3) |>
  pivot_wider(names_from = pais, values_from = us_bi)

# 3. Posicao liquida de investimento internacional (2o credor do G7): valor anual do MoF, sem API.
# Fonte: https://www.mof.go.jp/english/policy/international_policy/reference/iip/e2025.htm

write_xlsx(list(trimestral = bp_trimestral, mensal = bp_mensal, treasuries = tic),
           file.path(saida, "balanca de pagamentos.xlsx"))
message("BoJ: ", min(bp_mensal$date), " a ", max(bp_mensal$date), " | TIC ate ", max(tic$date))
print(tail(bp_trimestral, 4))
print(tail(tic, 1))

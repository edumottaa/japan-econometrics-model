# Forecast principal: aproxima o spread do satelite via choque fiscal (7).
variaveis <- c('ust2y','brent','ip_mundial','atividade','cpi_core','juro_curto','inclinacao','usdjpy')
em_log <- c('brent','ip_mundial','atividade','cpi_core','usdjpy')
producao <- 'src/Outputs/4- Forecast/jgb30y_5y com tendencia/producao'
fonte_modelo <- 'data/processed/bvar_producao_tendencia_jgb30_5_rho_0980'

# 1. Previsao base antes das condicoes domesticas e IRFs da mesma estimacao.
previsao <- readRDS(file.path(producao, 'previsao_base_0980.rds'))
F_base <- previsao$forecasts
post_boj <- readRDS(file.path(fonte_modelo, 'modelo.rds'))
irfs <- readRDS(file.path(fonte_modelo, 'irfs.rds'))
caminhos <- readRDS(file.path(producao, 'caminhos_novos.rds'))
oferta <- readRDS(file.path(producao, 'resposta oferta.rds'))
N <- length(variaveis); h <- dim(F_base)[2L]; S <- dim(F_base)[3L]
p <- as.integer(post_boj$last_draw$p)
datas <- origem + seq_len(h)
caminho_base <- caminhos |> filter(cenario == 'Base') |> arrange(date)
condicoes <- as.matrix(select(caminho_base, all_of(variaveis)))
mes_ancora <- match(yearmonth('2026 Dec'), datas)
alvo_juro <- 1.50
tolerancia_spread <- 0.25 # p.p. do spread por desvio-padrao do choque fiscal.
stopifnot(identical(attr(previsao, 'rho'), 0.980), identical(attr(post_boj, 'pesos_exponenciais')$rho, 0.980),
  identical(caminho_base$date, datas), identical(dim(F_base), c(N, h, S)),
  identical(dim(post_boj$posterior$A), c(N, N*p + 2L, S)),
  dim(irfs)[3L] >= h, dim(irfs)[4L] == S, !is.na(mes_ancora), is.na(condicoes[mes_ancora, 6L]))

# Ancora de dezembro por inovacoes conjuntas; depois propaga pelas defasagens.
condicionar_juro <- function(F, preservar_spread = FALSE) {
  for (s in seq_len(S)) {
    A <- post_boj$posterior$A[, seq_len(N*p), s]
    sigma <- post_boj$posterior$Sigma[, , s]
    estado_delta <- rep(0, N*p)
    for (j in mes_ancora:h) {
      delta <- drop(A %*% estado_delta)
      fixas <- which(is.finite(condicoes[j, ]))
      if (j == mes_ancora && preservar_spread) fixas <- union(fixas, 7L)
      Q <- sigma
      if (length(fixas)) {
        ganho <- sigma[, fixas, drop = FALSE] %*% solve(sigma[fixas, fixas, drop = FALSE])
        delta <- delta - drop(ganho %*% delta[fixas])
        Q <- sigma - ganho %*% sigma[fixas, , drop = FALSE]
        delta[fixas] <- 0
      }
      if (j == mes_ancora) {
        stopifnot(is.finite(Q[6L, 6L]), Q[6L, 6L] > 1e-12)
        delta <- delta + Q[, 6L]/Q[6L, 6L] * (alvo_juro - F[6L, j, s] - delta[6L])
      }
      F[, j, s] <- F[, j, s] + delta
      estado_delta <- c(delta, head(estado_delta, N*(p-1L)))
    }
  }
  F
}
F_base <- condicionar_juro(F_base)

# 2. Premissas do satelite. OIS2Y: ate o snapshot, media mensal observada; depois,
# spot + variacao da curva forward (Bloomberg). Fluxo futuro = media pos-YCC.
curva <- curvas |> filter(variavel=='ois2') |> arrange(horizonte_meses)
snapshot <- unique(as.Date(curva$data_snapshot))
n <- max(as.integer(datas-yearmonth(snapshot)))
f <- approx(curva$horizonte_meses,curva$taxa_pct,xout=0:n,rule=1)$y
termo <- ois2$ois2[ois2$date==snapshot]+(head(f,-1)+tail(f,-1))/2-f[1]
media_fluxo <- fluxo_estrangeiro |> filter(date>=yearmonth(POS_YCC),date<=origem) |> pull(fluxo) |> mean()
premissas <- tibble(date=datas,fluxo=media_fluxo,
  ois2=ifelse(datas<=yearmonth(snapshot),aux_satelite$ois2[match(datas,aux_satelite$date)],
    termo[match(datas,yearmonth(snapshot)+seq_len(n))]))

# 3. Variacao do spread prevista pelo satelite
novos <- aux_satelite |> filter(date<=origem) |> select(date,ois2,fluxo) |> bind_rows(premissas) |>
  mutate(ois_pos=100*(ois2-lag(ois2))*as.integer(date>=yearmonth(POS_YCC)),fluxo_l2=lag(fluxo,2)) |>
  filter(date %in% datas) |> as_tsibble(index=date)
stopifnot(all(is.finite(novos$ois_pos)),all(is.finite(novos$fluxo_l2)))
delta <- forecast(modelo_satelite,new_data=novos)$.mean/100   # pb -> p.p.

# 4. Propagar choques fiscais por sorteio, com a penalizacao da versao testada.
livres <- which(is.na(condicoes[, 7L]))
stopifnot(length(livres) > 0L, !1L %in% livres)
atraso <- outer(seq_len(h), livres, '-')
indice_irf <- pmax(atraso, 0L) + 1L
alvo <- condicoes[, 7L]
for (j in livres) alvo[j] <- alvo[j-1L] + delta[j]
penalizacao <- diag(tolerancia_spread^2, length(livres))

resumir <- function(F, cen, nome) {
  dimnames(F) <- list(variaveis, NULL, NULL)
  F[em_log, , ] <- exp(F[em_log, , ] / 100)
  as_tibble(t(rowMeans(F, dims = 2L))) |>
    mutate(date = datas, cenario = cen, modelo = nome, .before = 1)
}
modelo_fiscal <- 'BVAR + satelite (choque fiscal)'
resultados <- alvos <- trajetorias <- diagnosticos <- list()
for (cen in names(oferta)) {
  F0 <- sweep(F_base, 1:2, t(oferta[[cen]]), '+')
  F <- F0
  choques <- matrix(0, length(livres), S)
  for (s in seq_len(S)) {
    resposta <- array(irfs[, 7L, indice_irf, s], dim = c(N,h,length(livres)))
    for (j in seq_along(livres)) resposta[, atraso[, j] < 0, j] <- 0
    H <- matrix(resposta[7L, livres, , drop = FALSE], nrow = length(livres))
    choques[, s] <- solve(crossprod(H) + penalizacao, crossprod(H, alvo[livres] - F[7L, livres, s]))
    F[, , s] <- F[, , s] + matrix(matrix(resposta, nrow = N*h) %*% choques[, s], nrow = N)
  }
  F <- condicionar_juro(F, preservar_spread = TRUE)
  cenarios_brent <- caminhos |> filter(cenario == cen) |> arrange(date) |> pull(brent)
  fixas_brent <- which(is.finite(cenarios_brent))
  erro_brent <- max(abs(F[2L, fixas_brent, ] - cenarios_brent[fixas_brent]))
  erro_ancora <- max(abs(F[6L, mes_ancora, ] - alvo_juro))
  stopifnot(all(is.finite(F)), erro_brent < 1e-8, erro_ancora < 1e-8)
  spread_medio <- rowMeans(F[7L, , ])
  diagnosticos[[cen]] <- tibble(cenario = cen, sorteios = S, erro_brent, erro_ancora,
    erro_medio_spread_pp = mean(spread_medio[livres] - alvo[livres]),
    maior_choque_fiscal = max(abs(choques)))
  resultados[[cen]] <- bind_rows(resumir(F0, cen, 'BVAR original'), resumir(F, cen, modelo_fiscal))
  alvos[[cen]] <- premissas |> mutate(cenario = cen, alvo_spread_pb = 100*alvo,
    spread_forecast_pb = 100*spread_medio)
  trajetorias[[cen]] <- F
}
tabela <- bind_rows(resultados) |> pivot_longer(all_of(variaveis),names_to='variavel',values_to='valor')

# Armazenamento da saida; resumo_forecast.csv e a interface para JGB2Y/spreads/curva
trabalho <- file.path(saida,'forecast')
dir.create(trabalho,recursive=TRUE,showWarnings=FALSE)
write_csv(tabela |> mutate(date=as.Date(date)),file.path(trabalho,'forecasts.csv'))
write_csv(bind_rows(alvos) |> mutate(date=as.Date(date)),file.path(trabalho,'premissas.csv'))
write_csv(bind_rows(diagnosticos), file.path(trabalho, 'diagnosticos choques.csv'))
saveRDS(trajetorias, file.path(saida, 'trajetorias modelos.rds'))
tabela |> filter(modelo==modelo_fiscal) |>
  transmute(date=as.Date(date),cenario,variavel,media=valor) |>
  write_csv(file.path(saida,'resumo_forecast.csv'))

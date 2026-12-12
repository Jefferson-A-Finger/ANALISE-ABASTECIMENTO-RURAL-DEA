# =====================================================================================
# SCRIPT DA SEGUNDA ANÁLISE (MODELO B, OPERACIONAL): ESPECIFICAÇÕES B1, B2 E B3
# DEA-BCC orientado ao produto — sistemas rurais de Marechal Cândido Rondon – PR
# Jefferson Antônio Finger — TCC2 — Engenharia Civil — UTFPR Toledo
#
# Insumo:   X1 = despesa anual da associação (R$/ano), informada no levantamento de campo
# Produtos: Y1 = volume anual de água (m³/ano)   Y2 = famílias atendidas
#
# B1 — as 39 linhas da lista de campo (inclui a Linha Hermann, operada pelo SAAE, como referência); o dado que falta é tomado da linha mais parecida
#      (famílias, extensão de rede e profundidade do poço), proporcional ao nº de famílias.
# B2 — só as 17 linhas com dado de energia; o volume que falta é estimado como no B1.
# B3 — só as 7 linhas com despesa e volume informados (fora do TCC: n < 9).
# Robustez do B2 — fronteira só com as linhas de volume informado; as de volume estimado
#      são avaliadas contra ela, sem compô-la (mesmo critério do Modelo A).
#
# Entrada: Dados_Modelo_B.xlsx (abas B1, B2, B3). As colunas X_estimado e Y_estimado
# indicam o valor estimado; a origem de cada estimativa está em Imputacao_Modelo_B.xlsx.
# Linha eficiente com algum valor estimado recebe destaque ROXO na saída.
# =====================================================================================

# install.packages(c("deaR", "readxl", "writexl"))   # só na primeira vez
library(deaR); library(readxl); library(writexl)
setwd(dirname(file.choose()))   # escolha a planilha Dados_Modelo_B.xlsx na janela que abrir

roda_B <- function(aba, ref_so_informadas = FALSE) {
  b <- as.data.frame(read_excel("Dados_Modelo_B.xlsx", sheet = aba))
  n <- nrow(b)
  if (n < 9) warning(aba, ": ", n, " DMUs, abaixo do mínimo n >= 3(m+s) = 9 (baixa discriminação).")
  dados <- data.frame(DMU = b$DMU, X1_despesa = b$X_despesa_RS_ano,
                      Y1_volume = b$Y1_volume_m3_ano, Y2_familias = b$Y2_familias)
  stopifnot(!any(is.na(dados)), all(dados[, 2:4] > 0))
  dea <- make_deadata(dados, dmus = 1, inputs = 2, outputs = 3:4)
  ref <- if (ref_so_informadas) which(b$Y_estimado != "Sim") else 1:n

  # BCC (vrs) e CCR (crs); para as linhas fora da referência, uma a uma (pode não haver solução)
  phi_de <- function(rts) {
    p <- rep(NA_real_, n)
    r <- model_basic(dea, dmu_ref = ref, dmu_eval = ref, orientation = "oo", rts = rts)
    p[ref] <- efficiencies(r)
    for (k in setdiff(1:n, ref)) p[k] <- tryCatch(as.numeric(efficiencies(
      model_basic(dea, dmu_ref = ref, dmu_eval = k, orientation = "oo", rts = rts))),
      error = function(e) NA_real_)
    list(phi = p, res = r)
  }
  v <- phi_de("vrs"); cc <- phi_de("crs")
  escore <- round(1 / v$phi, 6); ccr <- round(1 / cc$phi, 6)
  estimado <- b$X_estimado == "Sim" | b$Y_estimado == "Sim"
  saida <- data.frame(N = b$N, DMU = b$DMU, X_estimado = b$X_estimado, Y_estimado = b$Y_estimado,
                      phi = round(v$phi, 6), escore = escore, ccr = ccr, escala = round(ccr / escore, 6),
                      situacao = ifelse(escore > 1.000001, "Acima da fronteira das informadas",
                                ifelse(escore >= 0.999999, "Eficiente", "Ineficiente")),
                      destaque = ifelse(abs(escore - 1) < 1e-6 & estimado, "ROXO (eficiente com dado estimado)", ""))
  saida <- saida[order(-saida$escore), ]
  e <- saida$escore[!is.na(saida$escore)]
  cat("\n==", aba, if (ref_so_informadas) "(robustez: fronteira só com volume informado)", "==\n")
  cat("DMUs:", n, "| eficientes:", sum(abs(e - 1) < 1e-6), "| média:", round(mean(e), 4),
      "| mediana:", round(median(e), 4), "| mínimo:", round(min(e), 4), "\n")
  print(saida, row.names = FALSE)
  list(saida = saida, res = v$res)
}

B1 <- roda_B("B1"); B2 <- roda_B("B2"); B3 <- roda_B("B3")
B2r <- roda_B("B2", ref_so_informadas = TRUE)
# Conferência (resolvido também em Python e em R/lpSolve):
#   B1: 39 DMUs | 4 eficientes | média 0,6670 | mediana 0,6922 | mínimo 0,1500 (Hermann)
#   B2: 17 DMUs | 5 eficientes | média 0,6964 | mediana 0,7312 | mínimo 0,1532 (Hermann)
#   B3:  7 DMUs | 6 eficientes | média 0,9755 | mediana 1,0000 | mínimo 0,8282 (Santo Ângelo)
#   Destaque roxo — B1: Cinco Cantos, Gruta / Vorá / Furão, Maracanã / Três Voltas, Wilhems / São João;
#                   B2: Gruta / Vorá / Furão, Maracanã / Três Voltas, Santos Dumont
#   Robustez do B2: escores acima de 1 indicam linha de volume estimado fora da fronteira das informadas.

# Benchmarks, alvos e folgas (B2, especificação adotada no TCC)
references(B2$res); targets(B2$res); slacks(B2$res); lambdas(B2$res)

write_xlsx(list(B1 = B1$saida, B2 = B2$saida, B3 = B3$saida, B2_robustez = B2r$saida),
           "Resultados_Modelo_B_R.xlsx")

## ---------------------------------------------------------------- GRÁFICO: escores com destaque roxo
png("Fig_escores_B1_B2.png", width = 2200, height = 1300, res = 220)
par(mfrow = c(1, 2), mar = c(4, 11, 2.5, 1))
for (x in list(list("B1", B1$saida), list("B2", B2$saida))) {
  s <- x[[2]][order(x[[2]]$escore), ]
  roxo <- s$destaque != ""
  cor <- ifelse(roxo, "#7B2FBE", ifelse(s$situacao == "Eficiente", "#B8860B", "#2F6DB5"))
  barplot(s$escore, names.arg = s$DMU, horiz = TRUE, las = 1, col = cor, border = NA,
          cex.names = 0.45, xlim = c(0, 1), xlab = "Escore BCC", main = paste("Modelo", x[[1]]))
  abline(v = 1, lty = 2)
}
dev.off()

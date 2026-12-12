# =====================================================================================
# SCRIPT DE CRUZAMENTO ENTRE AS ANÁLISES (C1 E C2) E SEGUNDA ETAPA
# C1 = Modelo A × Modelo B1     C2 = Modelo A × Modelo B2
#   Spearman entre os escores das linhas presentes nos dois modelos e
#   concordância das eficientes (nos dois, só em A, só em B, em nenhum)
# Viés de seleção do B2: Mann-Whitney entre os escores do Modelo A das linhas que entram
#   no B2 e das que ficam fora.
# Segunda etapa do Modelo A e do Modelo B: escores × condições físicas e ocorrências de 2017.
# Entradas: Resultados_Modelo_A_R.xlsx (01_modelo_A.R), Resultados_Modelo_B_R.xlsx
# (02_modelo_B.R), Dados_Modelo_B.xlsx e Planilha_Estatistica_DEA_40.xlsx (aba "Segunda_etapa").
# =====================================================================================

library(readxl); library(writexl)
setwd(dirname(file.choose()))

A <- as.data.frame(read_excel("Resultados_Modelo_A_R.xlsx"))
A <- A[!is.na(A$escore), c("N", "DMU", "escore")]

## ---------------------------------------------------------------- 1. CRUZAMENTOS C1 E C2
cruza <- function(aba, rotulo) {
  B <- as.data.frame(read_excel("Resultados_Modelo_B_R.xlsx", sheet = aba))[, c("N", "escore", "destaque")]
  names(B)[2] <- "escore_B"
  AB <- merge(A, B, by = "N")
  t <- cor.test(AB$escore, AB$escore_B, method = "spearman", exact = FALSE)
  AB$efic_A <- AB$escore >= 0.999999; AB$efic_B <- AB$escore_B >= 0.999999
  cat("\n==", rotulo, "| linhas nos dois modelos:", nrow(AB),
      "| rho =", round(unname(t$estimate), 3), "| p =", round(t$p.value, 3), "\n")
  print(table(Modelo_A = ifelse(AB$efic_A, "eficiente", "ineficiente"),
              Modelo_B = ifelse(AB$efic_B, "eficiente", "ineficiente")))
  AB$grupo <- ifelse(AB$efic_A & AB$efic_B, "eficiente nos dois",
              ifelse(AB$efic_A, "só no A", ifelse(AB$efic_B, "só no B", "nenhum")))
  AB
}
C1 <- cruza("B1", "C1 (A × B1)"); C2 <- cruza("B2", "C2 (A × B2)")
# Conferência: C1 n = 38, rho = 0,254 (p = 0,124); C2 n = 17, rho = 0,005 (p = 0,985)

# Viés de seleção: as linhas que entraram no B2 têm escores do Modelo A diferentes das demais?
# (universo: as 39 linhas da lista de campo, as mesmas do Modelo A)
b1 <- as.data.frame(read_excel("Dados_Modelo_B.xlsx", sheet = "B1"))$N
b2 <- as.data.frame(read_excel("Dados_Modelo_B.xlsx", sheet = "B2"))$N
Ael <- A[A$N %in% b1, ]
print(wilcox.test(Ael$escore[Ael$N %in% b2], Ael$escore[!Ael$N %in% b2], exact = FALSE))
# Conferência: n = 17 × 21; medianas 0,838 × 0,822; W = 185; p = 0,859

write_xlsx(list(C1 = C1, C2 = C2), "Cruzamento_C1_C2.xlsx")

## ---------------------------------------------------------------- 2. SEGUNDA ETAPA
ctx <- as.data.frame(read_excel("Planilha_Estatistica_DEA_40.xlsx",
                                sheet = "Segunda_etapa", n_max = 39))[, c(1, 4:10)]
names(ctx) <- c("N", "rede_lig", "profundidade", "nivel_dinamico",
                "cloro_2017", "ecoli_2017", "colif_totais_2017", "total_2017")
seg <- function(esc, rotulo, vars) {
  d <- merge(esc, ctx, by = "N")
  out <- do.call(rbind, lapply(vars, function(v) {
    ok <- !is.na(d[[v]])
    t  <- cor.test(d$escore[ok], d[[v]][ok], method = "spearman", exact = FALSE)
    data.frame(modelo = rotulo, variavel = v, n = sum(ok),
               rho = round(unname(t$estimate), 3), p = round(t$p.value, 3))
  }))
  print(out, row.names = FALSE); out
}
segA <- seg(A, "A", names(ctx)[-1])
# Esperado (Modelo A): profundidade +0,366 (p 0,028); nível dinâmico +0,194; demais p > 0,1
bB <- function(aba) { x <- as.data.frame(read_excel("Resultados_Modelo_B_R.xlsx", sheet = aba))
                      x[, c("N", "escore")] }
segB1 <- seg(bB("B1"), "B1", c("profundidade", "nivel_dinamico"))
segB2 <- seg(bB("B2"), "B2", c("profundidade", "nivel_dinamico"))
# Conferência: B1 prof. +0,146 (p 0,397), n. din. +0,197 (p 0,257);
#              B2 prof. +0,149 (p 0,582), n. din. +0,263 (p 0,326)
write_xlsx(rbind(segA, segB1, segB2), "Segunda_etapa_A_B.xlsx")

## ---------------------------------------------------------------- 3. GRÁFICO A × B (C1 e C2)
png("Fig_cruzamento_C1_C2.png", width = 2200, height = 1100, res = 220)
par(mfrow = c(1, 2), mar = c(4, 4.5, 2.5, 1))
for (x in list(list("C1 (A × B1)", C1), list("C2 (A × B2)", C2))) {
  AB <- x[[2]]
  cor <- ifelse(AB$destaque != "", "#7B2FBE", ifelse(AB$efic_A & AB$efic_B, "#B8860B", "#2F6DB5"))
  plot(AB$escore, AB$escore_B, pch = 16, col = cor, xlim = c(0, 1.05), ylim = c(0, 1.05),
       xlab = "Escore BCC – Modelo A", ylab = "Escore BCC – Modelo B", main = x[[1]], cex.main = 0.9)
  abline(v = 1, h = 1, col = "grey75"); abline(0, 1, lty = 2, col = "grey80")
  mtext(paste0("ρ = ", formatC(cor(AB$escore, AB$escore_B, method = "spearman"), 3, format = "f",
               decimal.mark = ","), "; n = ", nrow(AB)), side = 3, cex = 0.7)
}
dev.off()

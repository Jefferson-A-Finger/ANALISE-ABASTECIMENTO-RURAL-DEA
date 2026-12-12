# Eficiência dos sistemas rurais de abastecimento de água de Marechal Cândido Rondon – PR (DEA)

Análise estatística e scripts em R do Trabalho de Conclusão de Curso de Jefferson Antônio Finger (Engenharia Civil, UTFPR – Câmpus Toledo, 2026).

| Arquivo | Conteúdo |
|---|---|
| 01_modelo_A.R | Modelo A (estrutural), robustez e supereficiência |
| 02_modelo_B.R | Modelo B (operacional): especificações B1, B2, B3 e robustez do B2 |
| 03_cruzamento_segunda_etapa.R | Cruzamentos C1 (A × B1) e C2 (A × B2), viés de seleção (Mann-Whitney) e segunda etapa (Spearman) |
| Planilha_Estatistica_DEA_40.xlsx | Dados do Modelo A (aba Matriz_A_40) e da segunda etapa (aba Segunda_etapa), lidos pelos scripts 01 e 03 |
| Dados_cadastrais_SAAE_IAT.xlsx | Base cadastral de origem: 41 sistemas (Ofício nº 0844/2026), poços no IAT/SIGARH, lacunas de dados levantadas no início do trabalho e fontes |
| Dados_Modelo_B.xlsx | Dados do Modelo B (abas B1, B2, B3), com a marcação dos valores estimados |
| Imputacao_Modelo_B.xlsx | Critério das estimativas e linha de origem de cada valor estimado |

Pacotes: deaR, readxl, writexl (e lpSolve para a figura da fronteira).
Entrada: `Planilha_Estatistica_DEA_40.xlsx` (abas `Matriz_A_40` e `Segunda_etapa`) para os scripts 01 e 03 e `Dados_Modelo_B.xlsx` para o script 02, todos na mesma pasta dos scripts.

Observações sobre a planilha:
- A Linha Curvado, que consta do cadastro do SAAE, foi desconsiderada em todos os modelos por ser um sistema independente, que não é considerado linha rural; por isso não está na planilha.
- A Linha Três Voltas permanece na aba `Matriz_A_40` apenas como registro; o script do Modelo A a retira (rede e ligações cadastradas com a Linha Maracanã), de modo que o modelo roda com 39 linhas.
- Na coluna de fonte de captação, a Linha Ludwig deve constar como "Poço" (poço tubular de 88 m), para que entre na amostra homogênea de 35 linhas.

Como rodar: instale os pacotes (`install.packages(c("deaR", "readxl", "writexl", "lpSolve"))`), coloque a planilha na mesma pasta e rode os scripts na ordem 01 → 02 → 03. Cada script abre uma janela para escolher a planilha e grava os resultados (`.xlsx` e figuras) nessa mesma pasta.

Valores de conferência do Modelo A (BCC orientado ao produto, sem a Linha Três Voltas): 38 linhas com escore, 9 eficientes, média 0,7815 e mediana 0,8370.

Modelo B (BCC orientado ao produto): insumo = despesa anual da associação (R$/ano); produtos = volume anual de água (m³/ano) e famílias atendidas.
- B1: 39 linhas da lista de campo, as mesmas do Modelo A (inclui a Linha Hermann, operada pelo SAAE); o dado que falta é tomado da linha mais parecida (famílias, extensão de rede e profundidade do poço), proporcional ao nº de famílias.
- B2 (especificação principal): 17 linhas com dado de energia; só o volume que falta é estimado.
- B3: 7 linhas com despesa e volume informados (só para comparação; 7 < 9 DMUs).

Valores de conferência do Modelo B: B1 39 DMUs, 4 eficientes, média 0,6670; B2 17 DMUs, 5 eficientes, média 0,6964; B3 7 DMUs, 6 eficientes, média 0,9755. Famílias (Y2): cadastro do SAAE (2026) em todas as linhas.
Cruzamentos: C1 n = 38, ρ = 0,254 (p = 0,124); C2 n = 17, ρ = 0,005 (p = 0,985).
Na saída do script, a linha eficiente com valor estimado recebe o destaque "ROXO".

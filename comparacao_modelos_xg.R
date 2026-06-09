# ---- Comparação de Modelos: Meu xG vs StatsBomb xG ----

library(ggplot2)
library(dplyr)

# 1. Calculando a Correlação Estatística (ótimo número para citar no texto)
# A correlação de Pearson mede o quanto os dois modelos "concordam" entre si (vai de 0 a 1)
correlacao <- cor(chutes_modelo$xg_previsto, chutes_modelo$shot.statsbomb_xg, use = "complete.obs")
print(paste("Correlação entre os modelos:", round(correlacao, 3)))

# 2. Criando o Gráfico de Dispersão
grafico_comparacao <- ggplot(chutes_modelo, aes(x = xg_previsto, y = shot.statsbomb_xg)) +
  
  # Adiciona os pontos (chutes), colorindo se foi gol ou não
  geom_point(aes(color = as.factor(is_goal)), alpha = 0.5, size = 2) +
  
  # Desenha a linha de "Igualdade Perfeita" (y = x) em vermelho tracejado
  geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed", linewidth = 1) +
  
  # Configura as cores
  scale_color_manual(values = c("0" = "#7f8c8d", "1" = "#f1c40f"), 
                     labels = c("Não Gol", "Gol"), 
                     name = "Resultado Real") +
  
  # Títulos e rótulos
  labs(title = "Comparação de Modelos: Meu xG vs StatsBomb xG",
       subtitle = paste("Correlação (r) =", round(correlacao, 2), "- Pontos na linha vermelha indicam concordância perfeita"),
       x = "Probabilidade Prevista - Meu Modelo (Distância e Ângulo)",
       y = "Probabilidade Prevista - StatsBomb (Modelo Completo)",
       caption = "Dados: Copa do Mundo 2022") +
  
  # Tema limpo para o documento
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14))

# Exibe o gráfico
print(grafico_comparacao)

# 3. Salva o gráfico
ggsave("comparacao_modelos_xg.png", plot = grafico_comparacao, width = 8, height = 6, dpi = 300)

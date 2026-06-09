# install.packages("pROC", dependencies = TRUE)
library(pROC)

chutes_modelo <- read.csv("dados_limpos_copa22.csv")

set.seed(2022) 

amostra <- sample(c(TRUE, FALSE), nrow(chutes_modelo), replace = TRUE, prob = c(0.7, 0.3))

treino <- chutes_modelo[amostra, ]
teste <- chutes_modelo[!amostra, ]

print(paste("Quantidade de chutes para Treinar:", nrow(treino)))
print(paste("Quantidade de chutes para Testar:", nrow(teste)))

modelo_xg <- glm(is_goal ~ distancia + angulo, 
                 data = treino, 
                 family = binomial)

teste$xg_previsto <- predict(modelo_xg, newdata = teste, type = "response")

brier_score <- mean((teste$xg_previsto - teste$is_goal)^2)
print(paste("Brier Score:", round(brier_score, 4)))

roc_obj <- roc(teste$is_goal, teste$xg_previsto)
auc_valor <- auc(roc_obj)
print(paste("Área sob a Curva (AUC):", round(auc_valor, 4)))

plot(roc_obj, main = "Curva ROC - Modelo de Expected Goals", col = "darkblue", lwd = 2)

saveRDS(modelo_xg, "modelo_xg_final.rds")
write.csv(teste, "resultados_teste.csv", row.names = FALSE)

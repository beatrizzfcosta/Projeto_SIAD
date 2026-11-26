# modeling: Regressão Linear e Random Forest (Letícia)

library(rminer)

df <- readRDS("data/processed/vehicles_clean.rds")

# 2/3 treino, 1/3 teste (igual ao da Beatriz)
set.seed(42)
H <- holdout(df$price, ratio = 2/3, mode = "random")
treino <- df[H$tr, ]
teste  <- df[H$ts, ]

#1. REGRESSÃO LINEAR (LM)

# baseline: LM sem 'model'
treino_sem <- treino[, names(treino) != "model"]
teste_sem  <- teste[, names(teste) != "model"]

M_lm1 <- fit(price ~ ., data = treino_sem, model = "lm")
P_lm1 <- predict(M_lm1, teste_sem)
P_lm1[P_lm1 < 0] <- 0
res_lm1 <- mmetric(teste$price, P_lm1, c("MAE", "MAPE", "NMAE"))

# LM com 'model' (níveis novos do teste para "other")
teste_com <- teste
novos <- !(as.character(teste_com$model) %in% unique(as.character(treino$model)))
teste_com$model[novos] <- "other"

M_lm2 <- fit(price ~ ., data = treino, model = "lm")
P_lm2 <- predict(M_lm2, teste_com)
P_lm2[P_lm2 < 0] <- 0
res_lm2 <- mmetric(teste$price, P_lm2, c("MAE", "MAPE", "NMAE"))

# LM com 'model' + log(price)
treino_log <- treino
treino_log$log_price <- log(treino_log$price)
treino_log$price <- NULL

M_lm3 <- fit(log_price ~ ., data = treino_log, model = "lm")
P_lm3 <- exp(predict(M_lm3, teste_com))
res_lm3 <- mmetric(teste$price, P_lm3, c("MAE", "MAPE", "NMAE"))

saveRDS(P_lm3, "data/processed/pred_lm.rds")

#2. RANDOM FOREST (RF): Top 50 modelos (limite de 53 categorias do R)

top50 <- names(sort(table(treino$model), decreasing = TRUE))[1:50]

treino_rf <- treino
m_tr <- as.character(treino_rf$model)
m_tr[!(m_tr %in% top50)] <- "other"
treino_rf$model <- as.factor(m_tr)

teste_rf <- teste
m_ts <- as.character(teste_rf$model)
m_ts[!(m_ts %in% top50)] <- "other"
teste_rf$model <- factor(m_ts, levels = levels(treino_rf$model))

# RF amostra 5.000 linhas
set.seed(42)
amostra5k <- treino_rf[sample(nrow(treino_rf), 5000), ]
M_rf1 <- fit(price ~ ., data = amostra5k, model = "randomForest")
P_rf1 <- predict(M_rf1, teste_rf)
res_rf1 <- mmetric(teste$price, P_rf1, c("MAE", "MAPE", "NMAE"))

# RF amostra 20.000 linhas
set.seed(42)
amostra20k <- treino_rf[sample(nrow(treino_rf), 20000), ]
M_rf2 <- fit(price ~ ., data = amostra20k, model = "randomForest")
P_rf2 <- predict(M_rf2, teste_rf)
res_rf2 <- mmetric(teste$price, P_rf2, c("MAE", "MAPE", "NMAE"))

# RF amostra 20.000 linhas + log(price)
amostra20k_log <- amostra20k
amostra20k_log$log_price <- log(amostra20k_log$price)
amostra20k_log$price <- NULL

M_rf3 <- fit(log_price ~ ., data = amostra20k_log, model = "randomForest")
P_rf3 <- exp(predict(M_rf3, teste_rf))
res_rf3 <- mmetric(teste$price, P_rf3, c("MAE", "MAPE", "NMAE"))

saveRDS(P_rf2, "data/processed/pred_rf.rds")

# resumo e gráficos
tabela <- rbind(
  "LM (sem model)"        = res_lm1,
  "LM (com model)"        = res_lm2,
  "LM (model + log)"      = res_lm3,
  "RF 5k (top50)"         = res_rf1,
  "RF 20k (top50)"        = res_rf2,
  "RF 20k (top50 + log)"  = res_rf3
)
round(tabela, 3)

# gráfico 1 - Comparação do MAE entre os modelos
par(mar = c(10, 4, 4, 2) + 0.1)
barplot(
  tabela[, "MAE"],
  main = "Comparação do Erro Absoluto Médio (MAE) por Modelo",
  ylab = "MAE ($)",
  col = "steelblue",
  border = "white",
  las = 2,
  cex.names = 0.85
)

# gráfico 2 - Real vs Previsto
par(mar = c(5, 4, 4, 2) + 0.1)
mgraph(teste$price, P_rf2, graph = "RSC",
       main = "Preço Real vs. Previsto (Random Forest 20k)")

# gráfico 3: Curva REC - Regressão
mgraph(teste$price, P_rf2, graph = "REC",
       main = "Curva REC - Random Forest (20k)",
       Grid = 10)
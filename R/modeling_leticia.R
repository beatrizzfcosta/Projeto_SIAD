# modeling: Regressão Linear e Random Forest (Letícia)

library(rminer)

df <- readRDS("data/processed/vehicles_clean.rds")

# 2/3 treino, 1/3 teste
set.seed(42)
H <- holdout(df$price, ratio = 2/3, mode = "random")
treino <- df[H$tr, ]
teste  <- df[H$ts, ]

#1. REGRESSÃO LINEAR (LM)

# baseline: LM sem 'model'
treino_sem <- treino[, names(treino) != "model"]
teste_sem  <- teste[, names(teste) != "model"]

system.time(M_lm1 <- fit(price ~ ., data = treino_sem, model = "lm"))
P_lm1 <- predict(M_lm1, teste_sem)
n_neg_lm1 <- sum(P_lm1 < 0)
P_lm1[P_lm1 < 0] <- 0
res_lm1 <- mmetric(teste$price, P_lm1, c("MAE", "MAPE", "NMAE"))

# LM com 'model' (níveis novos do teste para "other")
teste_com <- teste
novos <- !(as.character(teste_com$model) %in% unique(as.character(treino$model)))
teste_com$model[novos] <- "other"

system.time(M_lm2 <- fit(price ~ ., data = treino, model = "lm"))
P_lm2 <- predict(M_lm2, teste_com)
n_neg_lm2 <- sum(P_lm2 < 0)
P_lm2[P_lm2 < 0] <- 0
res_lm2 <- mmetric(teste$price, P_lm2, c("MAE", "MAPE", "NMAE"))

# LM com 'model' + log(price)
treino_log <- treino
treino_log$log_price <- log(treino_log$price)
treino_log$price <- NULL

system.time(M_lm3 <- fit(log_price ~ ., data = treino_log, model = "lm"))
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
system.time(M_rf1 <- fit(price ~ ., data = amostra5k, model = "randomForest"))
P_rf1 <- predict(M_rf1, teste_rf)
res_rf1 <- mmetric(teste$price, P_rf1, c("MAE", "MAPE", "NMAE"))

# RF amostra 20.000 linhas
set.seed(42)
amostra20k <- treino_rf[sample(nrow(treino_rf), 20000), ]
system.time(M_rf2 <- fit(price ~ ., data = amostra20k, model = "randomForest"))
P_rf2 <- predict(M_rf2, teste_rf)
res_rf2 <- mmetric(teste$price, P_rf2, c("MAE", "MAPE", "NMAE"))

# RF amostra 20.000 linhas + log(price)
amostra20k_log <- amostra20k
amostra20k_log$log_price <- log(amostra20k_log$price)
amostra20k_log$price <- NULL

set.seed(42)
system.time(M_rf3 <- fit(log_price ~ ., data = amostra20k_log, model = "randomForest"))
P_rf3 <- exp(predict(M_rf3, teste_rf))
res_rf3 <- mmetric(teste$price, P_rf3, c("MAE", "MAPE", "NMAE"))

saveRDS(P_rf2, "data/processed/pred_rf.rds")
saveRDS(P_rf3, "data/processed/pred_rf_log.rds")

# previsoes negativas
n_neg_lm1; n_neg_lm2; sum(P_lm3 < 0); sum(P_rf2 < 0); sum(P_rf3 < 0)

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

cores_iter <- c("#2B5C8F", "#4EA8DE", "#2A9D8F", "#E9C46A", "#F4A261", "#E76F51")
cores_faixa <- c("#2B5C8F", "#E76F51")

# grafico 1 - MAE e MAPE por iteracao: LM e RF
png("figuras/lm_rf_mae_mape.png", width = 1200, height = 550)
par(mfrow = c(1, 2), mar = c(9, 4.5, 3, 1.5))
barplot(tabela[, "MAE"], las = 2, col = cores_iter, border = "white",
        cex.names = 0.85, ylim = c(0, max(tabela[, "MAE"]) * 1.12),
        main = "MAE por Modelo (LM e RF)", ylab = "MAE ($)")
barplot(tabela[, "MAPE"], las = 2, col = cores_iter, border = "white",
        cex.names = 0.85, main = "MAPE por Modelo (LM e RF)", ylab = "MAPE (%)")
par(mfrow = c(1, 1))
dev.off()

# grafico 2: RSC e Curva REC (rf20k)
png("figuras/rf20k_rsc_rec.png", width = 1300, height = 550)
par(mfrow = c(1, 2), mar = c(5, 4.5, 3.5, 1.5))
mgraph(teste$price, P_rf2, graph = "RSC",
       main = "Preco Real vs. Previsto (RF 20k)")
mgraph(teste$price, P_rf2, graph = "REC",
       main = "Curva REC - Random Forest (20k)", Grid = 10)
par(mfrow = c(1, 1))
dev.off()

# grafico 3: Real vs Previsto (LM_3, RF_2 e RF_3)
png("figuras/lm_rf_real_vs_previsto.png", width = 1500, height = 500)
par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1.5))
plot(teste$price, P_lm3, pch = ".", main = "LM_3 (model + log)",
     xlab = "Preco real ($)", ylab = "Preco previsto ($)")
abline(0, 1, col = "red", lwd = 1.5)

plot(teste$price, P_rf2, pch = ".", main = "RF_2 (20k, top 50)",
     xlab = "Preco real ($)", ylab = "Preco previsto ($)")
abline(0, 1, col = "red", lwd = 1.5)

plot(teste$price, P_rf3, pch = ".", main = "RF_3 (20k, top 50 + log)",
     xlab = "Preco real ($)", ylab = "Preco previsto ($)")
abline(0, 1, col = "red", lwd = 1.5)
par(mfrow = c(1, 1))
dev.off()

# grafico 4: MAE e MAPE por preco (RF_2 e RF_3)
faixa <- cut(teste$price,
             breaks = c(500, 5000, 10000, 20000, 40000, 100000),
             include.lowest = TRUE, dig.lab = 6)

mae_faixa <- rbind(
  "RF 20k (preco)"     = tapply(abs(teste$price - P_rf2), faixa, mean),
  "RF 20k (log(preco))" = tapply(abs(teste$price - P_rf3), faixa, mean)
)

mape_faixa <- rbind(
  "RF 20k (preco)"     = tapply(abs(teste$price - P_rf2) / teste$price * 100, faixa, mean),
  "RF 20k (log(preco))" = tapply(abs(teste$price - P_rf3) / teste$price * 100, faixa, mean)
)

png("figuras/rf2_rf3_por_faixa.png", width = 1300, height = 550)
par(mfrow = c(1, 2), mar = c(7, 4.5, 3, 1.5))
barplot(mae_faixa, beside = TRUE, legend.text = TRUE,
        col = cores_faixa, border = "white",
        args.legend = list(x = "topleft", bty = "n"),
        ylim = c(0, max(mae_faixa, na.rm = TRUE) * 1.12),
        las = 2, cex.names = 0.85,
        main = "MAE por faixa de preco (RF_2 vs RF_3)", ylab = "MAE ($)")
barplot(mape_faixa, beside = TRUE, legend.text = TRUE,
        col = cores_faixa, border = "white",
        args.legend = list(x = "topright", bty = "n"),
        las = 2, cex.names = 0.85,
        main = "MAPE por faixa de preco (RF_2 vs RF_3)", ylab = "MAPE (%)")
par(mfrow = c(1, 1))
dev.off()
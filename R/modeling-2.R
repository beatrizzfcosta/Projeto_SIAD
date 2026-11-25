# Modeling: SVM, Rede Neuronal e Árvore de Decisão (Beatriz)
library(rminer)
library(rpart)

df <- readRDS("data/processed/vehicles_clean.rds")

# Holdout: 2/3 treino, 1/3 teste, amostragem aleatória (Aula 4-1)
set.seed(42)
H <- holdout(df$price, ratio = 2/3, mode = "random")
treino <- df[H$tr, ]
teste  <- df[H$ts, ]
nrow(treino); nrow(teste)


# SVM: Teste de tempo com amostras pequenas do treino (2000, 5000, 10000, 20000)
# Amostra de 2000 linhas
set.seed(42)
amostra <- treino[sample(nrow(treino), 2000), ]
system.time(M_svm <- fit(price ~ ., data = amostra, model = "svm"))
P_svm <- predict(M_svm, teste)
mmetric(teste$price, P_svm, c("MAE", "MAPE", "NMAE"))

# Amostra de 5000 linhas
set.seed(42)
amostra <- treino[sample(nrow(treino), 5000), ]
system.time(M_svm <- fit(price ~ ., data = amostra, model = "svm"))
P_svm <- predict(M_svm, teste)
mmetric(teste$price, P_svm, c("MAE", "MAPE", "NMAE"))

# Amostra de 10000 linhas
set.seed(42)
amostra <- treino[sample(nrow(treino), 10000), ]
system.time(M_svm <- fit(price ~ ., data = amostra, model = "svm"))
P_svm <- predict(M_svm, teste)
mmetric(teste$price, P_svm, c("MAE", "MAPE", "NMAE"))

# Amostra de 20000 linhas
set.seed(42)
amostra <- treino[sample(nrow(treino), 20000), ]
system.time(M_svm <- fit(price ~ ., data = amostra, model = "svm"))
P_svm <- predict(M_svm, teste)
mmetric(teste$price, P_svm, c("MAE", "MAPE", "NMAE"))

# Amostra de 40000 linhas - demora muito tempo
# set.seed(42)
# amostra <- treino[sample(nrow(treino), 40000), ]
# system.time(M_svm <- fit(price ~ ., data = amostra, model = "svm"))
# P_svm <- predict(M_svm, teste)
# mmetric(teste$price, P_svm, c("MAE", "MAPE", "NMAE"))

saveRDS(P_svm, "data/processed/pred_svm.rds")

# Importância das variáveis no SVM (modelo de 20000 linhas)
set.seed(42)
pequena <- amostra[sample(nrow(amostra), 2000), ]
I <- Importance(M_svm, data = pequena)
imp <- I$imp
names(imp) <- names(pequena)
sort(round(imp, 3), decreasing = TRUE)

# SVM só com as 6 variáveis mais importantes
set.seed(42)
amostra <- treino[sample(nrow(treino), 20000), ]
system.time(M_svm3 <- fit(price ~ car_age + cylinders + type + odometer + manufacturer + fuel,
                          data = amostra, model = "svm"))
P_svm3 <- predict(M_svm3, teste)
mmetric(teste$price, P_svm3, c("MAE", "MAPE", "NMAE"))

# SVM só com 4 variáveis
set.seed(42)
amostra <- treino[sample(nrow(treino), 20000), ]
system.time(M_svm3 <- fit(price ~ car_age + odometer + manufacturer + type, data = amostra, model = "svm"))
P_svm3 <- predict(M_svm3, teste)
mmetric(teste$price, P_svm3, c("MAE", "MAPE", "NMAE"))

# SVM só com 2 variáveis
set.seed(42)
amostra <- treino[sample(nrow(treino), 20000), ]
system.time(M_svm3 <- fit(price ~ car_age + odometer, data = amostra, model = "svm"))
P_svm3 <- predict(M_svm3, teste)
mmetric(teste$price, P_svm3, c("MAE", "MAPE", "NMAE"))

# Rede Neuronal: Teste de tempo com amostras pequenas do treino
# Amostra de 2000 linhas
set.seed(42)
amostra <- treino[sample(nrow(treino), 2000), ]
set.seed(42)
system.time(M_mlp <- fit(price ~ ., data = amostra, model = "mlp"))
P_mlp <- predict(M_mlp, teste)
mmetric(teste$price, P_mlp, c("MAE", "MAPE", "NMAE"))

# Número de entradas com e sem model
ncol(model.matrix(price ~ ., data = amostra))
ncol(model.matrix(price ~ . - model, data = amostra))

# Rede Neuronal sem model (amostra de 2000 linhas)
set.seed(42)
amostra <- treino[sample(nrow(treino), 2000), ]
set.seed(42)
system.time(M_mlp <- fit(price ~ . - model, data = amostra, model = "mlp"))
P_mlp <- predict(M_mlp, teste)
mmetric(teste$price, P_mlp, c("MAE", "MAPE", "NMAE"))

# Amostra de 5000 linhas
set.seed(42)
amostra <- treino[sample(nrow(treino), 5000), ]
set.seed(42)
system.time(M_mlp <- fit(price ~ . - model, data = amostra, model = "mlp"))
P_mlp <- predict(M_mlp, teste)
mmetric(teste$price, P_mlp, c("MAE", "MAPE", "NMAE"))

# Amostra de 10000 linhas
set.seed(42)
amostra <- treino[sample(nrow(treino), 10000), ]
set.seed(42)
system.time(M_mlp <- fit(price ~ . - model, data = amostra, model = "mlp"))
P_mlp <- predict(M_mlp, teste)
mmetric(teste$price, P_mlp, c("MAE", "MAPE", "NMAE"))

# Amostra de 20000 linhas
set.seed(42)
amostra <- treino[sample(nrow(treino), 20000), ]
set.seed(42)
system.time(M_mlp <- fit(price ~ . - model, data = amostra, model = "mlp"))
P_mlp <- predict(M_mlp, teste)
mmetric(teste$price, P_mlp, c("MAE", "MAPE", "NMAE"))

# Amostra de 40000 linhas
set.seed(42)
amostra <- treino[sample(nrow(treino), 40000), ]
set.seed(42)
system.time(M_mlp <- fit(price ~ . - model, data = amostra, model = "mlp"))
P_mlp <- predict(M_mlp, teste)
mmetric(teste$price, P_mlp, c("MAE", "MAPE", "NMAE"))

# Treino completo (128916 linhas)
set.seed(42)
system.time(M_mlp <- fit(price ~ . - model, data = treino, model = "mlp"))
P_mlp <- predict(M_mlp, teste)
mmetric(teste$price, P_mlp, c("MAE", "MAPE", "NMAE"))

saveRDS(P_mlp, "data/processed/pred_mlp.rds")

# Árvore de decisão
# Mesma amostra de 20000 linhas do SVM, para comparar
set.seed(42)
amostra <- treino[sample(nrow(treino), 20000), ]
system.time(M_dt <- fit(price ~ ., data = amostra, model = "rpart"))
P_dt <- predict(M_dt, teste)
mmetric(teste$price, P_dt, c("MAE", "MAPE", "NMAE"))

# Treino completo (128916 linhas)
system.time(M_dt_full <- fit(price ~ ., data = treino, model = "rpart"))
P_dt_full <- predict(M_dt_full, teste)
mmetric(teste$price, P_dt_full, c("MAE", "MAPE", "NMAE"))

# Desenhar a árvore (o modelo rpart está dentro de @object)
png("figuras/arvore_decisao.png", width = 1600, height = 1000)
plot(M_dt_full@object, uniform = TRUE, margin = 0.1)
text(M_dt_full@object, cex = 0.6, pretty = 1)
dev.off()

# Importância das variáveis segundo a árvore
round(M_dt_full@object$variable.importance, 0)

# Número de folhas
sum(M_dt_full@object$frame$var == "<leaf>")

# Árvore com cp = 0.001
system.time(M_dt2 <- fit(price ~ ., data = treino, model = "rpart",
                         control = rpart.control(cp = 0.001)))
sum(M_dt2@object$frame$var == "<leaf>")
P_dt2 <- predict(M_dt2, teste)
mmetric(teste$price, P_dt2, c("MAE", "MAPE", "NMAE"))

# Árvore com cp = 0.0001
system.time(M_dt3 <- fit(price ~ ., data = treino, model = "rpart",
                         control = rpart.control(cp = 0.0001)))
sum(M_dt3@object$frame$var == "<leaf>")
P_dt3 <- predict(M_dt3, teste)
mmetric(teste$price, P_dt3, c("MAE", "MAPE", "NMAE"))

saveRDS(P_dt3, "data/processed/pred_arvore.rds")

# Gráficos dos resultados
# Lê as previsões guardadas, sem treinar os modelos outra vez
P_svm    <- readRDS("data/processed/pred_svm.rds")
P_mlp    <- readRDS("data/processed/pred_mlp.rds")
P_arvore <- readRDS("data/processed/pred_arvore.rds")

# Gráfico 1: MAE de cada modelo no conjunto de teste
mae <- c(SVM            = mmetric(teste$price, P_svm,    "MAE"),
         "Rede neuronal" = mmetric(teste$price, P_mlp,    "MAE"),
         "Árvore"        = mmetric(teste$price, P_arvore, "MAE"))
mae
png("figuras/mae_por_modelo.png", width = 800, height = 600)
barplot(mae, main = "MAE por modelo (conjunto de teste)", ylab = "MAE ($)")
dev.off()


# Gráfico 2: preço real vs previsto (linha vermelha = previsão perfeita)
png("figuras/real_vs_previsto.png", width = 1500, height = 500)
par(mfrow = c(1, 3))   # 3 gráficos lado a lado
plot(teste$price, P_svm, pch = ".", main = "SVM",
     xlab = "Preço real", ylab = "Preço previsto")
abline(0, 1, col = "red")
plot(teste$price, P_mlp, pch = ".", main = "Rede neuronal",
     xlab = "Preço real", ylab = "Preço previsto")
abline(0, 1, col = "red")
plot(teste$price, P_arvore, pch = ".", main = "Árvore",
     xlab = "Preço real", ylab = "Preço previsto")
abline(0, 1, col = "red")
par(mfrow = c(1, 1))   # voltar a 1 gráfico
dev.off()


# Gráfico 3: MAE e MAPE por faixa de preço real
faixa <- cut(teste$price, breaks = c(500, 5000, 10000, 20000, 40000, 100000),
             include.lowest = TRUE, dig.lab = 6)
table(faixa)   # quantos carros em cada faixa

# MAE por faixa ($)
mae_faixa <- rbind(SVM             = tapply(abs(teste$price - P_svm),    faixa, mean),
                   "Rede neuronal" = tapply(abs(teste$price - P_mlp),    faixa, mean),
                   "Árvore"        = tapply(abs(teste$price - P_arvore), faixa, mean))
round(mae_faixa, 0)
png("figuras/mae_por_faixa.png", width = 900, height = 600)
barplot(mae_faixa, beside = TRUE, legend.text = TRUE,
        args.legend = list(x = "topleft"), cex.names = 0.8,
        main = "MAE por faixa de preço", xlab = "Preço real ($)", ylab = "MAE ($)")
dev.off()

# MAPE por faixa (%)
mape_faixa <- rbind(SVM             = tapply(abs(teste$price - P_svm)    / teste$price * 100, faixa, mean),
                    "Rede neuronal" = tapply(abs(teste$price - P_mlp)    / teste$price * 100, faixa, mean),
                    "Árvore"        = tapply(abs(teste$price - P_arvore) / teste$price * 100, faixa, mean))
round(mape_faixa, 1)
png("figuras/mape_por_faixa.png", width = 900, height = 600)
barplot(mape_faixa, beside = TRUE, legend.text = TRUE,
        args.legend = list(x = "topright"), cex.names = 0.8,
        main = "MAPE por faixa de preço", xlab = "Preço real ($)", ylab = "MAPE (%)")
dev.off()

# Gráfico 4: MAE consoante o tamanho da amostra de treino
# (valores dos outputs dos testes de tamanho acima)
linhas_svm <- c(2000, 5000, 10000, 20000, 40000)
mae_svm    <- c(4519.5, 4245.0, 4013.0, 3781.2, 3587.2)
linhas_mlp <- c(2000, 5000, 10000, 20000, 40000, 128916)
mae_mlp    <- c(6575.4, 5580.6, 4961.3, 4515.1, 4305.7, 4163.9)

png("figuras/mae_vs_tamanho_amostra.png", width = 800, height = 600)
plot(linhas_mlp, mae_mlp, type = "b", col = "blue", ylim = c(3500, 7000),
     main = "MAE vs tamanho da amostra de treino",
     xlab = "Linhas de treino", ylab = "MAE ($)")
lines(linhas_svm, mae_svm, type = "b", col = "red")
legend("topright", legend = c("SVM", "Rede neuronal"), col = c("red", "blue"), lty = 1)
dev.off()
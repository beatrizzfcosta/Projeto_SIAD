# Modeling: SVM, Rede Neuronal e Árvore de Decisão 

#install.packages("rpart.plot")
library(rpart.plot)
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

# Árvore só para interpretar (figura): sem model, para os rótulos serem legíveis
M_dt_interp <- fit(price ~ . -model, data = treino, model = "rpart")
sum(M_dt_interp@object$frame$var == "<leaf>")   # número de folhas

# Versão final com o pacote rpart.plot (não dado em aula; usado só para desenhar a árvore,
# porque permite partir os rótulos compridos em várias linhas)
# função que parte os rótulos compridos em linhas de ~40 caracteres
quebra_linha <- function(x, labs, digits, varlen, faclen) {
  labs <- gsub(",", ", ", labs)   # espaço depois das vírgulas, para poder partir
  sapply(labs, function(l) paste(strwrap(l, width = 40), collapse = "\n"))
}

# faclen = 0: nomes completos das categorias; digits = -6: números sem notação científica
png("figuras/arvore_decisao.png", width = 2400, height = 1200)
rpart.plot(M_dt_interp@object, split.fun = quebra_linha, faclen = 0, digits = -6)
dev.off()

# Regras da árvore em texto (valores exatos de cada divisão e folha)
print(M_dt_interp@object)

# Gráficos dos resultados
# Lê as previsões guardadas, sem treinar os modelos outra vez
P_svm    <- readRDS("data/processed/pred_svm.rds")
P_mlp    <- readRDS("data/processed/pred_mlp.rds")
P_arvore <- readRDS("data/processed/pred_arvore.rds")

# Quantas previsões são negativas (um preço negativo não faz sentido)
sum(P_svm < 0); sum(P_mlp < 0); sum(P_arvore < 0)

cores_modelos <- c("#2B5C8F", "#4EA8DE", "#E9C46A", "#2A9D8F", "#E76F51")

# Gráfico 1: MAE de cada modelo no conjunto de teste
mae <- c(SVM             = mmetric(teste$price, P_svm,    "MAE"),
         "Rede neuronal" = mmetric(teste$price, P_mlp,    "MAE"),
         "Árvore"        = mmetric(teste$price, P_arvore, "MAE"),
         "Random Forest" = mmetric(teste$price, P_rf2,    "MAE"),
         "Reg. Linear"   = mmetric(teste$price, P_lm3,    "MAE"))
mae
png("figuras/mae_por_modelo.png", width = 800, height = 600)
barplot(mae, col = cores_modelos, border = "white",
        ylim = c(0, max(mae) * 1.15),
        main = "MAE por modelo (conjunto de teste)", ylab = "MAE ($)")
dev.off()


# Gráfico 2: preço real vs previsto (linha vermelha = previsão perfeita)
png("figuras/real_vs_previsto.png", width = 1500, height = 950)
par(mfrow = c(2, 3), mar = c(4.5, 4.5, 3, 1.5))   # 2 linhas x 3 colunas

plot(teste$price, P_svm, pch = ".", main = "SVM (20k)",
     xlab = "Preço real ($)", ylab = "Preço previsto ($)")
abline(0, 1, col = "red", lwd = 1.5)

plot(teste$price, P_mlp, pch = ".", main = "Rede neuronal (full, sem model)",
     xlab = "Preço real ($)", ylab = "Preço previsto ($)")
abline(0, 1, col = "red", lwd = 1.5)

plot(teste$price, P_arvore, pch = ".", main = "Árvore (cp = 0.0001)",
     xlab = "Preço real ($)", ylab = "Preço previsto ($)")
abline(0, 1, col = "red", lwd = 1.5)

plot(teste$price, P_rf2, pch = ".", main = "Random Forest - RF_2 (20k, top 50)",
     xlab = "Preço real ($)", ylab = "Preço previsto ($)")
abline(0, 1, col = "red", lwd = 1.5)

plot(teste$price, P_lm3, pch = ".", main = "Regressão Linear - LM_3 (model + log)",
     xlab = "Preço real ($)", ylab = "Preço previsto ($)")
abline(0, 1, col = "red", lwd = 1.5)

par(mfrow = c(1, 1))   # voltar a 1 gráfico
dev.off()


# Gráfico 3: MAE e MAPE por faixa de preço real (1 representante por modelo)
faixa <- cut(teste$price, breaks = c(500, 5000, 10000, 20000, 40000, 100000),
             include.lowest = TRUE, dig.lab = 6)
table(faixa)   # quantos carros em cada faixa

# MAE por faixa ($)
mae_faixa <- rbind(SVM             = tapply(abs(teste$price - P_svm),    faixa, mean),
                   "Rede neuronal" = tapply(abs(teste$price - P_mlp),    faixa, mean),
                   "Árvore"        = tapply(abs(teste$price - P_arvore), faixa, mean),
                   "Random Forest" = tapply(abs(teste$price - P_rf2),    faixa, mean),
                   "Reg. Linear"   = tapply(abs(teste$price - P_lm3),    faixa, mean))
round(mae_faixa, 0)
png("figuras/mae_por_faixa.png", width = 1000, height = 600)
barplot(mae_faixa, beside = TRUE, legend.text = TRUE,
        col = cores_modelos, border = "white",
        ylim = c(0, max(mae_faixa, na.rm = TRUE) * 1.15),
        args.legend = list(x = "topleft", bty = "n"), cex.names = 0.85,
        main = "MAE por faixa de preço", xlab = "Preço real ($)", ylab = "MAE ($)")
dev.off()

# MAPE por faixa (%)
mape_faixa <- rbind(SVM             = tapply(abs(teste$price - P_svm)    / teste$price * 100, faixa, mean),
                    "Rede neuronal" = tapply(abs(teste$price - P_mlp)    / teste$price * 100, faixa, mean),
                    "Árvore"        = tapply(abs(teste$price - P_arvore) / teste$price * 100, faixa, mean),
                    "Random Forest" = tapply(abs(teste$price - P_rf2)    / teste$price * 100, faixa, mean),
                    "Reg. Linear"   = tapply(abs(teste$price - P_lm3)    / teste$price * 100, faixa, mean))
round(mape_faixa, 1)
png("figuras/mape_por_faixa.png", width = 1000, height = 600)
barplot(mape_faixa, beside = TRUE, legend.text = TRUE,
        col = cores_modelos, border = "white",
        ylim = c(0, max(mape_faixa, na.rm = TRUE) * 1.15),
        args.legend = list(x = "topright", bty = "n"), cex.names = 0.85,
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
# Modeling: SVM e Rede Neuronal (Beatriz)
library(rminer)

df <- readRDS("data/processed/vehicles_clean.rds")

# Holdout: 2/3 treino, 1/3 teste, amostragem aleatória (Aula 4-1)
set.seed(42)   
H <- holdout(df$price, ratio = 2/3, mode = "random")
treino <- df[H$tr, ]
teste  <- df[H$ts, ]
nrow(treino); nrow(teste)

# SVM: Teste de tempo com amostras pequenas do treino (2000, 5000, 10000)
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

saveRDS(P_svm, "data/processed/pred_svm.rds")

# Rede Neuronal: Teste de tempo com amostras pequenas do treino (2000, 5000, 10000)
# Amostra de 2000 linhas
set.seed(42)
amostra <- treino[sample(nrow(treino), 2000), ]
set.seed(42)
system.time(M_mlp <- fit(price ~ ., data = amostra, model = "mlp"))
P_mlp <- predict(M_mlp, teste)
mmetric(teste$price, P_mlp, c("MAE", "MAPE", "NMAE"))

ncol(model.matrix(price ~ ., data = amostra))
ncol(model.matrix(price ~ . - model, data = amostra))

set.seed(42)
amostra <- treino[sample(nrow(treino), 2000), ]
set.seed(42)
system.time(M_mlp <- fit(price ~ . - model, data = amostra, model = "mlp"))
P_mlp <- predict(M_mlp, teste)
mmetric(teste$price, P_mlp, c("MAE", "MAPE", "NMAE"))

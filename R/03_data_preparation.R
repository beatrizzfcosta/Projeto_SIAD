# data preparation 

# pacotes usados na aula para imputação
#install.packages("rminer")
#install.packages("kknn")
library(rminer)
library(kknn)

#1. Carregar os dados brutos
csv_file <- "data/raw/vehicles.csv"
df <- read.csv(csv_file, na.strings = c("", "NA"))

#2. Remoção das colunas irrelevantes/vazias/redundantes à partida

cols_remover <- c("id", "size", "county", "url", "region_url", "image_url", "description", "lat", "long", "updated_date", "address_street", "address_city", "address_state", "address_postal_code", "image_urls", "monthly_payment", "other_attributes")

# garante que só tenta remover colunas que existem mesmo em df
cols_existentes <- intersect(cols_remover, names(df))
df <- df[, !(names(df) %in% cols_existentes)]

# conferir quantas colunas sobraram
dim(df)

#3. análise Price

summary(df$price)

quantile(df$price, probs = c(0, 0.005, 0.01, 0.02, 0.05, 0.1, 0.9, 0.95, 0.98, 0.99, 0.995, 1), na.rm = TRUE)

# quantidade de NAs
sum(is.na(df$price))

# quantidade de carros com preços a 0/negativo ou muito baixos (<500)
sum(df$price <= 0, na.rm = TRUE)
sum(df$price > 0 & df$price < 500, na.rm = TRUE)

# preços muito elevados
sum(df$price > 150000, na.rm = TRUE)
sum(df$price > 250000, na.rm = TRUE)

# boxplot do preço antes da filtragem (identificar outliers por visualização)
# escala logarítmica porque há preços até 1e24; os preços 0 ficam de fora (não existe log de 0)
# linhas vermelhas = limites escolhidos (500 e 100000)
png("figuras/prep_boxplot_price_antes.png", width = 800, height = 600)
boxplot(df$price[df$price > 0], log = "y",
        main = "Preço antes da filtragem (escala logarítmica)",
        ylab = "Preço ($)",
        col = "lightblue")
abline(h = c(500, 100000), col = "red", lty = 2)
dev.off()

# valor total linhas antes de filtrar o price
n_antes_price <- nrow(df)

# filtragem de price (500 a 100000)
df <- df[df$price >= 500 & df$price <= 100000, ]

# quantas linhas foram removidas e como ficou a distribuição
n_antes_price - nrow(df)
nrow(df)
summary(df$price)

# boxplot do preço depois da filtragem
# já não precisa de escala logarítmica porque o máximo é 100000
png("figuras/prep_boxplot_price_depois.png", width = 800, height = 600)
boxplot(df$price,
        main = "Preço depois da filtragem (500 $ a 100 000 $)",
        ylab = "Preço ($)",
        col = "lightblue")
dev.off()

#4. A análise e filtragem de year e odometer para tratar outliers
# year análise
summary(df$year)
quantile(df$year, probs = c(0, 0.005, 0.01, 0.05, 0.95, 0.99, 1), na.rm = TRUE)
sum(is.na(df$year))

sum(is.na(df$year) | df$year < 1950 | df$year > 2026)

# odometer análise
summary(df$odometer)
quantile(df$odometer, probs = c(0, 0.005, 0.01, 0.05, 0.95, 0.99, 0.995, 1), na.rm = TRUE)
sum(df$odometer < 0, na.rm = TRUE)
sum(df$odometer == 0, na.rm = TRUE)
sum(df$odometer > 300000, na.rm = TRUE)
sum(df$odometer > 500000, na.rm = TRUE)

# filtragem year e odometer
n_antes_yo <- nrow(df)

# aplica a filtragem de acordo com os percentis
df <- df[!is.na(df$year) & df$year >= 1950 & df$year <= 2026 & !is.na(df$odometer) & df$odometer >= 1 & df$odometer <= 350000, ]

# quantas linhas foram removidas e como ficou a distribuição
n_antes_yo - nrow(df)
nrow(df)
summary(df$year)
summary(df$odometer)

# boxplot após limpeza odometer
png("figuras/prep_boxplot_odometer.png", width = 800, height = 600)
boxplot(df$odometer,
        main = "Distribuição do odometer após limpeza",
        ylab = "Quilometragem / milhas",
        col = "lightblue")
dev.off()

#5. Criação da variável "car_age"

names(df)
df$car_age <- max(df$year) - df$year
summary(df$car_age)

#6. missings de condition, fuel, transmission, title_status e cylinders 

cols_cat <- c("condition", "fuel", "transmission", "title_status")

# coloca o cylinders formatado de forma correta
df$cylinders_num <- as.numeric(sub("^\\s*([0-9]+).*", "\\1", trimws(as.character(df$cylinders))))

# cylinders: mediana por marca e modelo, depois imputation com mediana global
mediana_marca_modelo <- tapply(df$cylinders_num, paste(df$manufacturer, df$model), median, na.rm = TRUE)
na_cyl <- which(is.na(df$cylinders_num))
df$cylinders_num[na_cyl] <- mediana_marca_modelo[paste(df$manufacturer[na_cyl], df$model[na_cyl])]

mediana_cylinders <- median(df$cylinders_num[!is.na(df$cylinders_num)])
df <- imputation("value", df, "cylinders_num", Value = mediana_cylinders)

# passa o resultado para df$cylinders e remove a coluna auxiliar
df$cylinders <- round(df$cylinders_num)
df$cylinders_num <- NULL

# normaliza vazios para NA e converte categóricas para factor
for (col in cols_cat) {
  x <- trimws(as.character(df[[col]]))
  x[x == ""] <- NA
  df[[col]] <- as.factor(x)
}

# contar NAs/vazios nas variáveis
sapply(df[cols_cat], function(x) sum(is.na(x)))
sum(is.na(df$cylinders))
table(df$cylinders, useNA = "ifany")

for (col in cols_cat) {
  print(table(df[[col]], useNA = "ifany"))
}

# condition e title_status "unknown" antes do imputation
levels(df$condition) <- c(levels(df$condition), "unknown")
df <- imputation("value", df, "condition", Value = "unknown")

levels(df$title_status) <- c(levels(df$title_status), "unknown")
df <- imputation("value", df, "title_status", Value = "unknown")

# fuel e transmission: moda com imputation
moda_fuel <- names(which.max(table(df$fuel)))
df <- imputation("value", df, "fuel", Value = moda_fuel)

moda_transmission <- names(which.max(table(df$transmission)))
df <- imputation("value", df, "transmission", Value = moda_transmission)

#confirmar se funcionou
colSums(is.na(df[c("cylinders", cols_cat)]))

# gráfico da distribuição de cylinders após imputação
png("figuras/prep_cylinders.png", width = 800, height = 600)
barplot(table(df$cylinders),
        main = "Distribuição de cylinders após imputação",
        xlab = "Nº de cylinders",
        ylab = "Nº de veículos",
        col = "steelblue",
        border = "white")
dev.off()

nrow(df)

#7. Tratamento do Model(reduzir cardinalidade, agrupando modelos raros e normalizando o texto)

# analisar valores vazios
sum(is.na(df$model) | trimws(as.character(df$model)) == "")

# total modelos unicos
x_raw <- trimws(as.character(df$model))
x_norm <- tolower(gsub("[[:space:]]+", " ", x_raw))

length(unique(x_raw[!is.na(x_raw) & x_raw != ""]))

# mostrar a mudança com a normalização
length(unique(x_norm[!is.na(x_norm) & x_norm != ""]))

# modelos mais frequentes
head(sort(table(x_norm[x_norm != ""]), decreasing = TRUE), 20)

tab_model <- table(x_norm[!is.na(x_norm) & x_norm != ""])
sum(tab_model <= 5)
sum(tab_model <= 10)

# apagar linha quando model é NA/vazio
df <- df[!is.na(df$model) & trimws(as.character(df$model)) != "", ]

# normalização já sem NAs/vazios
m <- tolower(gsub("[[:space:]]+", " ", trimws(as.character(df$model))))

# agrupar modelos raros em other
cont <- table(m)
raros <- names(cont[cont < 50])
m[m %in% raros] <- "other"

df$model <- m

# resultado final
length(unique(df$model))
head(sort(table(df$model), decreasing = TRUE), 15)
nrow(df)

#8. Tratar VIN (o mesmo carro anunciado várias vezes)

# VIN inválidos passam a NA
# Um VIN verdadeiro tem 17 caracteres. Os que têm outro tamanho ou são só zeros não identificam nenhum carro.
vin_invalido <- !is.na(df$VIN) & (nchar(df$VIN) != 17 | df$VIN == "00000000000000000")

sum(vin_invalido)              # quantos VIN inválidos
df$VIN[vin_invalido] <- NA

# Converter posting_date de texto para data/hora
# (formato original: "2026-11-02T19:24:16-0800")
df$posting_date <- as.POSIXct(df$posting_date, format = "%Y-%m-%dT%H:%M:%S%z")

sum(is.na(df$posting_date))    # confirmar que nenhuma data falhou (deve dar 0)

# Ordenar do anúncio mais recente para o mais antigo
df <- df[order(df$posting_date, decreasing = TRUE), ]

# Analisar os VIN repetidos: mudaram de preço ou não?

# ficar só com as linhas cujo VIN aparece mais de uma vez
vin_rep <- df$VIN[!is.na(df$VIN) & duplicated(df$VIN)]
dados_rep <- df[!is.na(df$VIN) & df$VIN %in% vin_rep, ]

# separar os preços por VIN (uma lista: cada VIN com os seus preços)
precos_por_vin <- split(dados_rep$price, dados_rep$VIN)

# quantos VIN diferentes estão repetidos
length(precos_por_vin)

# o preço mudou? (mais de um preço diferente para o mesmo VIN)
mudou <- sapply(precos_por_vin, function(p) length(unique(p)) > 1)
sum(mudou)                              # nº de VIN com mudança de preço
round(mean(mudou) * 100, 1)             # % de VIN com mudança de preço

# subiu ou desceu? Compara o preço mais recente com o mais antigo
# (p[1] é o mais recente, p[length(p)] é o mais antigo)
diferenca <- sapply(precos_por_vin, function(p) p[1] - p[length(p)])

sum(diferenca < 0)                      # preço desceu
sum(diferenca > 0)                      # preço subiu
summary(diferenca[diferenca != 0])      # quanto mudou (em $)

# Marcar os repetidos
# duplicated() dá TRUE quando o VIN já apareceu numa linha anterior.
# Como está ordenado, a 1ª vez que cada VIN aparece é o anúncio
# mais recente, e esse fica.
# Os VIN que são NA não contam como repetidos.
repetido <- !is.na(df$VIN) & duplicated(df$VIN)

sum(repetido)                  # quantos anúncios repetidos

# Remover os repetidos e registar quantas linhas saíram
n_antes_vin <- nrow(df)

df <- df[!repetido, ]

n_antes_vin - nrow(df)         # linhas removidas (deve ser igual a sum(repetido))
nrow(df)                       # linhas que ficaram

dim(df)

#9. Tratar Missings de type, drive, manufacturer, paint_color
# NAs no momento da imputação (quantidade e percentagem)
n_na   <- colSums(is.na(df[c("type", "drive", "paint_color", "manufacturer")]))
pct_na <- round(n_na / nrow(df) * 100, 1)
data.frame(n_na, pct_na)

# carros sem manufacturer: que modelo têm?
sem_marca <- df[is.na(df$manufacturer), ]
nrow(sem_marca)                                       # quantos são
sum(sem_marca$model == "other")                       # quantos têm model "other"
head(sort(table(sem_marca$model), decreasing = TRUE), 12)   # modelos mais comuns

# manufacturer: valor fixo "unknown" (como condition e title_status no passo 6)
# É tratado primeiro porque é usado no hot deck para comparar carros
df <- imputation("value", df, "manufacturer", Value = "unknown")

# colunas usadas pelo hot deck para medir se dois carros são parecidos
# (o price fica de fora porque é a variável que vamos prever)
cols_parecido <- c("manufacturer", "model", "year", "odometer",
                   "cylinders", "fuel", "transmission")

# type: cada NA recebe o type do carro mais parecido (hot deck, 1 vizinho)
temp <- df[, c("type", cols_parecido)]
for (col in c("type", "manufacturer", "model", "fuel", "transmission")) {
  temp[[col]] <- as.factor(temp[[col]])     # o hot deck precisa de factors
}
set.seed(42)   # o hot deck escolhe ao acaso entre carros igualmente parecidos
temp <- imputation("hotdeck", temp, "type", Value = 1)
df$type <- as.character(temp$type)

# drive: mesma lógica do type
temp <- df[, c("drive", cols_parecido)]
for (col in c("drive", "manufacturer", "model", "fuel", "transmission")) {
  temp[[col]] <- as.factor(temp[[col]])
}
set.seed(42)
temp <- imputation("hotdeck", temp, "drive", Value = 1)
df$drive <- as.character(temp$drive)

# paint_color: a cor não se deduz das outras colunas -> valor fixo "unknown"
df <- imputation("value", df, "paint_color", Value = "unknown")

# confirmar que já não há NAs (deve dar 0 nas três)
colSums(is.na(df[c("type", "drive", "paint_color")]))

# ver como ficaram as categorias
table(df$type)
table(df$drive)
table(df$paint_color)
table(df$manufacturer)

#10. Localização: region e state

# quantos carros há em cada region
carros_por_region <- table(df$region)
summary(as.numeric(carros_por_region))

# quantas regions têm menos de 100 carros
sum(carros_por_region < 100)

# preço mediano por estado 
preco_por_state <- tapply(df$price, df$state, median)
preco_por_state <- preco_por_state[order(preco_por_state)]
# gráfico de barras
png("figuras/prep_preco_por_estado.png", width = 1200, height = 600)
barplot(
  preco_por_state,
  main = "Preço mediano por estado",
  ylab = "Preço mediano ($)",
  col = "steelblue",
  border = "white",
  las = 2
)
dev.off()

# quantos carros há em cada estado
sort(table(df$state))

# region: demasiadas classes com poucos carros -> remover
df$region <- NULL

colSums(is.na(df))

#11. Seleção de atributos

# VIN: já foi usado para remover repetidos, agora é só um identificador
length(unique(df$VIN))

# title: texto livre do anúncio (ex.: "2022 Ford Explorer ST")
length(unique(df$title))
head(df$title, 5)

# address_country: quase tudo igual?
table(df$address_country, useNA = "ifany")

# posting_date: que período cobre?
range(df$posting_date)

# year e car_age: dizem a mesma coisa?
head(df[, c("year", "car_age")], 5)

# Decisão: remover colunas que não ajudam a prever o preço
# VIN: identificador (já usado para remover repetidos)
# title: texto quase único que repete year, manufacturer e model
# address_country: quase sempre "US"
# posting_date: período de apenas ~1 mês
# year: informação igual à de car_age (car_age = 2026 - year)
df$VIN             <- NULL
df$title           <- NULL
df$address_country <- NULL
df$posting_date    <- NULL
df$year            <- NULL

# confirmar
dim(df) # 193375     19
colSums(is.na(df))    # agora deve dar 0 em todas

# Rever as restantes colunas: têm relação com o preço?

# seller_type: dealer (stand) ou owner (particular)
table(df$seller_type)
tapply(df$price, df$seller_type, median)
png("figuras/prep_preco_seller_type.png", width = 800, height = 600)
boxplot(df$price ~ df$seller_type, main = "Preço por tipo de vendedor",
        xlab = "", ylab = "Preço ($)", col = "lightblue")
dev.off()

# delivery_available: 1 = faz entrega, 0 = não faz
table(df$delivery_available)
tapply(df$price, df$delivery_available, median)

# odometer_broken: 1 = conta-quilómetros avariado
table(df$odometer_broken)
tapply(df$price, df$odometer_broken, median)

# odometer_rolled_over: 1 = conta-quilómetros "deu a volta"
table(df$odometer_rolled_over)
tapply(df$price, df$odometer_rolled_over, median)

# image_count: número de fotos no anúncio (numérica)
summary(df$image_count)
cor(df$image_count, df$price)      # correlação de Pearson (Aula 3-1)
preco_por_fotos <- tapply(df$price, df$image_count, median)
png("figuras/prep_preco_por_fotos.png", width = 800, height = 600)
barplot(preco_por_fotos, main = "Preço mediano por nº de fotos",
        xlab = "Nº de fotos", ylab = "Preço mediano ($)",
        col = "steelblue", border = "white")
dev.off()

#12. Converter os tipos das colunas

# tipo de cada coluna antes da conversão
sapply(df, class)

# colunas de texto que são categorias -> factor
cols_factor <- c("manufacturer", "model", "condition", "fuel", "title_status",
                 "transmission", "drive", "type", "paint_color", "state",
                 "seller_type")

# colunas 0/1 (sim/não) -> factor
cols_binarias <- c("delivery_available", "odometer_broken", "odometer_rolled_over")

# converter todas (for sobre as colunas, como na aula)
for (col in c(cols_factor, cols_binarias)) {
  df[[col]] <- as.factor(df[[col]])
}

# tipo de cada coluna depois da conversão
sapply(df, class)

# quantas categorias tem cada factor
sapply(df[c(cols_factor, cols_binarias)], nlevels)

# guardar o que foi feito até agora
saveRDS(df, "data/processed/vehicles_clean.rds")

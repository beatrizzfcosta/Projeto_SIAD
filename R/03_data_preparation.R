# data preparation 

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

# valor total linhas antes de filtrar o price
n_antes_price <- nrow(df)

# filtragem de price (500 a 100000)
df <- df[df$price >= 500 & df$price <= 100000, ]

# quantas linhas foram removidas e como ficou a distribuição
n_antes_price - nrow(df)
nrow(df)
summary(df$price)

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

#5. Criação da variável "car_age"

names(df)
df$car_age <- max(df$year) - df$year
summary(df$car_age)
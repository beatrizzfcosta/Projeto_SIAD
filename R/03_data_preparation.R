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

#filtragem de price (500 a 100000)
df <- df[df$price >= 500 & df$price <= 100000, ]

#quantas linhas foram removidas e como ficou a distribuição
n_antes_price - nrow(df)
nrow(df)
summary(df$price)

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

#6. missings de condition, fuel, transmission, title_status e cylinders 

cols_cat <- c("condition", "fuel", "transmission", "title_status")

# coloca o cylinders formatado de forma correta
df$cylinders_num <- as.numeric(sub("^\\s*([0-9]+).*", "\\1", trimws(as.character(df$cylinders))))
df$cylinders <- df$cylinders_num
df$cylinders_num <- NULL

# contar NAs/vazios nas variáveis
sapply(df[cols_cat], function(x) sum(is.na(x) | trimws(as.character(x)) == ""))

# contar NAs e ver valores de cylinders
sum(is.na(df$cylinders))
table(df$cylinders, useNA = "ifany")

for (col in cols_cat) {
  print(table(df[[col]], useNA = "ifany"))
}

# cylinders: mediana por marca e modelo, depois mediana global
med_mod <- tapply(df$cylinders, paste(df$manufacturer, df$model), median, na.rm = TRUE)
df$cylinders[is.na(df$cylinders)] <- med_mod[paste(df$manufacturer, df$model)][is.na(df$cylinders)]
df$cylinders[is.na(df$cylinders)] <- median(df$cylinders, na.rm = TRUE)

#moda
moda <- function(x) {
  x <- x[!is.na(x) & x != ""]
  names(which.max(table(x)))
}

#Coloca "unknown ou moda
for (col in cols_cat) {
  x <- trimws(as.character(df[[col]]))
  miss <- is.na(x) | x == ""
  fill <- if (col %in% c("condition", "title_status")) "unknown" else moda(x)
  x[miss] <- fill
  df[[col]] <- x
}

#confirmar se funcionou
colSums(is.na(df[c("cylinders", cols_cat)]))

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

# guardar o que foi feito até agora
saveRDS(df, "data/processed/vehicles_clean.rds")

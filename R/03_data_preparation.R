# data preparation 

#1. Carregar os dados brutos
csv_file <- "data/raw/vehicles.csv"
df <- read.csv(csv_file, na.strings = c("", "NA"))

#2. Remoção das colunas irrelevantes/vazias/redundantes à partida

cols_remover <- c("id", "size", "county", "url", "region_url", "image_url", "description", "lat", "long", "updated_date", "address_street", "address_city", "address_state", "address_postal_code", "image_urls", "monthly_payment", "other_attributes")

# Garante que só tenta remover colunas que existem mesmo em df
cols_existentes <- intersect(cols_remover, names(df))
df <- df[, !(names(df) %in% cols_existentes)]

#3. Conferir quantas colunas sobraram
dim(df)


# data_understanding

# Carregar os dados
# na.strings = c("", "NA") -> as células vazias passam a contar como missing (NA).
# Sem isto, nas colunas de texto um valor vazio "" não conta como NA.
csv_file <- "/Users/beatrizfimadacosta/Projeto_SIAD/data/raw/vehicles.csv"
df <- read.csv(csv_file, na.strings = c("", "NA"))

# Resumo geral de cada coluna
summary(df)

# Número de linhas e colunas
dim(df)

# Identificar a quantidade de missings por coluna (quantidade e percentagem)
n_na   <- colSums(is.na(df))
print(n_na)
pct_na <- round(n_na / nrow(df) * 100, 1)
print(pct_na)

missings <- data.frame(n_na, pct_na)
missings <- missings[order(-missings$pct_na), ]   # ordenar: mais missings primeiro
missings

# Identificar o tipo atual cada coluna
# str() mostra o tipo e os primeiros valores de cada coluna
str(df)

# Identificar a quantidade de valores diferentes tem cada coluna de texto
# Poucos valores diferentes -> provavelmente é uma categoria (factor)
# Quase tantos valores como linhas -> é texto livre ou identificador (fica chr)

colunas_texto <- names(df)   #  só as colunas chr

# unique() dá os valores diferentes; na.omit() tira os NA antes de contar
n_valores <- sapply(df[colunas_texto], function(x) length(unique(na.omit(x))))

sort(n_valores)   # ordenar do menor para o maior

# Identificar se há linhas duplicadas 
sum(duplicated(df))       # linhas inteiras repetidas
sum(duplicated(df$id))    # ids repetidos
sum(duplicated(df$VIN)) 

# Identificar a quantidade de carros com price igual a zero 
sum(df$price == 0, na.rm = TRUE)  
# Identificar a quantidade de carros com price igual ou maior a 1000000 
sum(df$price >= 1000000, na.rm = TRUE)  

#Identificar a quantidade de carros acima de 1000000km
sum(df$odometer >= 1000000, na.rm = TRUE)  

# Identificar as linhas quase vazias
na_por_linha <- rowSums(is.na(df))   
table(na_por_linha)


df = read.csv("link")
summary(df)
df$fixed.acidity = as.numeric(df$fixed.acidity)

df$Hora = as.numeric(substr(df$Time, 1, 2))

df$Date <- as.Date(df$Date, format="%d/%m/%Y")
df$Mes <- as.factor(months(df$Date))
df$DiaSemana <- as.factor(weekdays(df$Date))

df[which(is.na(df)),]
nrow(df)  

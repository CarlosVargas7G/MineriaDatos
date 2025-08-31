setwd("/home/carlosvargas/proyecto/Iniciativa_Aporta/EDA")
getwd()        # Confirmar ruta
list.files()   # Debe mostrar "calidad_aire.csv"

# 📌 Cargar librerías
library(readr)
library(dplyr)

# 📌 Leer el archivo
calidad_aire <- read_csv("calidad_aire.csv")

# 📌 Renombrar columnas para quitar paréntesis y espacios
calidad_aire <- calidad_aire %>%
  rename(
    O3 = `O3 (ug/m3)`,
    PM10 = `PM10 (ug/m3)`,
    PM25 = `PM25 (ug/m3)`,
    CO = `CO (mg/m3)`,
    NO = `NO (ug/m3)`,
    NO2 = `NO2 (ug/m3)`,
    SO2 = `SO2 (ug/m3)`
  )

# 📌 Revisar resultado
print(calidad_aire)


library(ggplot2)

# 📌 Gráfico de O3 a lo largo del tiempo
ggplot(calidad_aire, aes(x = Fecha, y = O3)) +
  geom_line(color = "blue", size = 1.2) +
  geom_point(color = "darkblue", size = 3) +
  labs(
    title = "Evolución del Ozono (O3)",
    x = "Fecha",
    y = "O3 (ug/m3)"
  ) +
  theme_minimal()


# 📌 Instalar ggplot2 si no está instalado
install.packages("ggplot2")

# 📌 Cargar la librería
library(ggplot2)

# 📌 Ahora sí, generar el gráfico
ggplot(calidad_aire, aes(x = Fecha, y = O3)) +
  geom_line(color = "blue", size = 1.2) +
  geom_point(color = "darkblue", size = 3) +
  labs(
    title = "Evolución del Ozono (O3)",
    x = "Fecha",
    y = "O3 (ug/m3)"
  ) +
  theme_minimal()






library(readr)
library(ggplot2)
library(Hmisc)
library(corrplot)
library(dplyr)



calidad_aire <- read_csv("calidad_aire.csv")

# Vista rápida
print(head(calidad_aire))


str(calidad_aire)
summary(calidad_aire)
Hmisc::describe(calidad_aire)


calidad_aire <- rename(calidad_aire, c( `O3 (ug/m3)`= "O3" ))
calidad_aire <- rename(calidad_aire, c( `PM10 (ug/m3)`= "PM10" ))
calidad_aire <- rename(calidad_aire, c( `PM25 (ug/m3)`= "PM25" ))
calidad_aire <- rename(calidad_aire, c( `CO (mg/m3)`= "CO" ))
calidad_aire <- rename(calidad_aire, c( `NO (ug/m3)`= "NO" ))
calidad_aire <- rename(calidad_aire, c( `NO2 (ug/m3)`= "NO2" ))
calidad_aire <- rename(calidad_aire, c( `SO2 (ug/m3)`= "SO2" ))


calidad_aire <- calidad_aire %>%
  rename(
    O3   = `O3 (ug/m3)`,
    PM10 = `PM10 (ug/m3)`,
    PM25 = `PM25 (ug/m3)`,
    CO   = `CO (mg/m3)`,
    NO   = `NO (ug/m3)`,
    NO2  = `NO2 (ug/m3)`,
    SO2  = `SO2 (ug/m3)`
  )



par(mfrow = c(1, 2))
hist(calidad_aire$O3, main = "Histograma O3",
     xlab = "O3 (ug/m3)", ylab = "Frecuencia", col = "skyblue", breaks = 20)
hist(calidad_aire$PM10, main = "Histograma PM10",
     xlab = "PM10 (ug/m3)", ylab = "Frecuencia", col = "orange", breaks = 20)


hist_PM10 <- hist(calidad_aire$PM10, main = "", 
                  xlab = "PM10 (ug/m3)", ylab = "Frecuencia", 
                  breaks = 1000, xlim = c(0,150))


hist_O3 <- hist(calidad_aire$O3, main = "", 
                xlab = "O3 (ug/m3)", ylab = "Frecuencia", 
                breaks = 1000, xlim = c(0,150))


str(calidad_aire)


calidad_aire$Fecha <- as.Date(calidad_aire$Fecha, format("%d/%m/%Y"))
str(calidad_aire$Fecha)


unique(calidad_aire$Provincia)
calidad_aire$Provincia <- as.factor(calidad_aire$Provincia)
levels(calidad_aire$Provincia)

colnames(calidad_aire)

calidad_aire <- read_delim(
  "https://datosabiertos.jcyl.es/web/jcyl/risp/es/medio-ambiente/calidad_aire_historico/1284212629698.csv",
  delim = ";", 
  col_names = TRUE, 
  locale = locale(encoding = "WINDOWS-1252")
)


colnames(calidad_aire)
head(calidad_aire)
unique(calidad_aire$Provincia)


unique(calidad_aire$Provincia)
calidad_aire$Provincia <- as.factor(calidad_aire$Provincia)
levels(calidad_aire$Provincia)


str(calidad_aire)


unique(calidad_aire$Estacion)
calidad_aire$Estacion <- as.factor(calidad_aire$Estacion)
levels(calidad_aire$Estacion)


is.na(calidad_aire) 

any(is.na(calidad_aire)) 


sum(is.na(calidad_aire)) 

mean(is.na(calidad_aire)) 

colSums(is.na(calidad_aire)) 

colMeans(is.na(calidad_aire), round(2)) 


calidad_aire_SV <- calidad_aire[,-which(colMeans(is.na(calidad_aire)) >= 0.50)]


colMeans(is.na(calidad_aire_SV), round(2))

columnas_numericas <- which(sapply(calidad_aire, is.numeric))

cols_mean <- rep(NA, ncol(calidad_aire))


cols_mean[columnas_numericas] <- 
  colMeans(calidad_aire[, columnas_numericas], na.rm = TRUE)


calidad_aire_SinNA <- 
  for (x in columnas_numericas) {
    calidad_aire[is.na(calidad_aire[,x]), x] <- round(cols_mean[x],2)
  }




View (calidad_aire)

sum(is.na(calidad_aire))

par(mfrow=c(1,1))
histograma <- hist(calidad_aire$O3, main = "", 
                   xlab = "O3", ylab = "Frecuencia", 
                   breaks = 1000, xlim = c(0,150))
histograma

par(mfrow=c(1,1))
histograma <- hist(calidad_aire$O3, main = "", 
                   xlab = "O3", ylab = "Frecuencia", 
                   breaks = 1000, xlim = c(0,150))
histograma

library(plyr)

calidad_aire <- rename(calidad_aire, c("O3 (ug/m3)" = "O3"))

library(dplyr)

calidad_aire <- calidad_aire %>%
  rename(
    O3   = `O3 (ug/m3)`,
    PM10 = `PM10 (ug/m3)`,
    PM25 = `PM25 (ug/m3)`,
    CO   = `CO (mg/m3)`,
    NO   = `NO (ug/m3)`,
    NO2  = `NO2 (ug/m3)`,
    SO2  = `SO2 (ug/m3)`
  )


colnames(calidad_aire)


par(mfrow=c(1,1))
histograma <- hist(calidad_aire$O3, main = "", 
                   xlab = "O3", ylab = "Frecuencia", 
                   breaks = 1000, xlim = c(0,150))
histograma



boxplot.stats(calidad_aire$O3)

boxplot.stats(calidad_aire$O3)


calidad_aire_NoOut <- calidad_aire[!(calidad_aire$O3 %in% outliers$out), ]


calidad_aire_NoOut <- calidad_aire[!(calidad_aire$O3 %in% outliers$out), ]
boxplot(calidad_aire_NoOut$O3, horizontal = TRUE, xlab ="O3 (ug/m3)")
str(calidad_aire_NoOut)


# Detectar outliers en la variable O3
outliers <- boxplot.stats(calidad_aire$O3)

# outliers$out contiene los valores atípicos
outliers$out[1:10]   # ejemplo: mostrar los primeros 10 outliers


# Crear un nuevo dataframe sin outliers de O3
calidad_aire_NoOut <- calidad_aire[!(calidad_aire$O3 %in% outliers$out), ]

# Verificar con un boxplot limpio
boxplot(calidad_aire_NoOut$O3, horizontal = TRUE, xlab ="O3 (ug/m3)")

# Revisar la estructura de la nueva tabla
str(calidad_aire_NoOut)

str(calidad_aire_NoOut)



par(mfrow=c(1,2))  #Dividir el cuadro del grafico en dos 
boxplot(calidad_aire$O3, xlab ="03 (ug/m3)") #Creacion del boxplot 
#con la tabla con outliers
boxplot(calidad_aire_NoOut$O3, xlab ="O3 (ug/m3)") #Creacion del boxplot con
#la tabla sin outliers


count(calidad_aire, "Provincia")


#Generamos el grafico de barras para ver la distribucion que presenta la variable
par(mfrow=c(1,1))
ggplot_provincias <- ggplot(calidad_aire) + 
  geom_bar(mapping = aes(x = Provincia, fill=Provincia))+ 
  xlab("Provincias")+
  ylab("NÂº observaciones")+
  theme(axis.text.x = element_text(angle = 30))
ggplot_provincias

eliminar_Madrid <- calidad_aire$Provincia %in% c("Madrid")

calidad_aire_SM <- calidad_aire[!eliminar_Madrid,]

count(calidad_aire_SM, "Provincia")

calidad_aire_SM$Provincia <- droplevels(calidad_aire_SM$Provincia)

levels(calidad_aire_SM$Provincia)



ggplot_provincias_SM <- ggplot(calidad_aire_SM) + 
  geom_bar(mapping = aes(x = Provincia, fill=Provincia))+ 
  xlab("Provincias")+
  ylab("NÂº observaciones")+
  theme(axis.text.x = element_text(angle = 30))
ggplot_provincias_SM


num_variables <- calidad_aire[,c(2,3,4,5,6,7,8)]


correlation <- cor(num_variables)
correlation

par(mfrow=c(1,1))
corrplot(correlation, method = "square")
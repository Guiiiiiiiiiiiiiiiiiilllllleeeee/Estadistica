

#-------------------------------------------------------------------
# OBTENCIÍON DE DATOS SOBRE EL PIB(2019) ()
#-------------------------------------------------------------------


##Codigo sacado directamente de la fuente https://ourworldindata.org/grapher/gdp-worldbank?time=2019&overlay=download-data



# Busca los datos
df <- read.csv("https://ourworldindata.org/grapher/gdp-per-capita-worldbank.csv?v=1&csvType=filtered&useColumnShortNames=true&time=2019",header = TRUE)
#SI NO FUNCIONA INSTALARLO DE FORMA LOCAL df <- read.csv("pib.csv")

df <- na.omit(df)
df$year<- NULL
df$owid_region<-NULL
df$entity<-NULL
names(df)[names(df) == "ny_gdp_pcap_pp_kd"] <- "PIB"
PIB<-df$PIB

summary(PIB)



# ----------------------------------------------------------------------------
# 1) CUARTILES Y  MEDIDADS DE DISPERSIÓN
#----------------------------------------------------------------------------

#Se desactiva la numeración centifica en R
options(scipen = 999)


# Cuartiles (Q1, Q2, Q3)
cuartiles <- quantile(PIB, probs = c(0.25, 0.50, 0.75), na.rm = TRUE)

# Rango
min_val <- min(PIB, na.rm = TRUE)
max_val <- max(PIB, na.rm = TRUE)
R <- max_val - min_val


# Rango intercuartílico 
iqr_val <- IQR(PIB, na.rm = TRUE)

# Cuasivarianza (s2) y cuasidesviación típica (s) 
s2 <- var(PIB, na.rm = TRUE)
s  <- sd(PIB, na.rm = TRUE)

# Varianza poblacional y desviación típica poblacional
sigma2 <- ((length(PIB) - 1) / length(PIB)) * s2
sigma  <- sqrt(sigma2)

# CV
media <- mean(PIB, na.rm = TRUE)
cv_poblacional <- sigma / abs(media)
cv_muestral    <- s / abs(media)

# Tabla resumen de medidas
resultados <- data.frame(
  Medida = c("Mínimo", "Q1", "Mediana", "Q3", "Máximo","Media", "Rango", "Rango Intercuartílico", "Cuasivarianza (s2)", "Cuasidesviación típica (s)", 
             "Varianza poblacional (σ2)", "Desviación poblacional (σ)", 
             "CV Poblacional", "CV Muestral"),
  Valor = c(min_val, cuartiles[1], cuartiles[2], cuartiles[3], max_val,
            media, R, iqr_val, s2, s, sigma2, sigma, cv_poblacional, cv_muestral)
)

print(resultados, row.names = FALSE)


#-------------------------------------------------------------------------
# 2)  AGRUPACIÓN EN k = 5 INTERVALOS Y TABLA DE FRECUENCIAS
#---------------------------------------------------------------------------
k  <- 5

# Límites de los k = 5 intervalos
cortes <- seq(min_val, max_val, length.out = k)

# Agrupación en intervalos
intervalos <- cut(PIB, breaks = cortes, include.lowest = TRUE, right = FALSE)

# Frecuencias absolutas (fi), relativas (fri) y acumuladas (Fi, Fri)
fi <- as.numeric(table(intervalos))
fri <- fi / sum(fi)
Fi <- cumsum(fi)
Fri <- cumsum(fri)

# Marcas de clase
marcas_clase <- (cortes[-length(cortes)] + cortes[-1]) / 2

# Tabla de frecuencias
tabla_frecuencias <- data.frame(
  Intervalo   = levels(intervalos),
  Marca_Clase = round(marcas_clase, 2),
  fi          = fi,
  fri          = round(fri, 4),
  Fi          = Fi,
  Fri          = round(Fri, 4)
)

print(tabla_frecuencias, row.names = FALSE)


# ------------------------------------------------------------------
# 3) GRÁFICOS: HISTOGRAMA Y DIAGRAMA DE CAJA 
#---------------------------------------------------------------------

par(mfrow = c(1, 3))# Codigo para que se vea las dos tablas

# A) Histograma 
hist(PIB,
     breaks = cortes,
     include.lowest = TRUE,
     right = FALSE,
     main = "Histograma(PIB)",
     xlab = "PIB per cápita",
     ylab = "Frecuencia absoluta (fi)",
     col = "steelblue",
     border = "white")

# B) Boxplot
boxplot(PIB,
        main = "Boxplot(PIB)",
        ylab = "PIB per cápita",
        col = "lightblue",
        outline = TRUE)

# -------------------------------------------------------------------------------
# 4) VALORES ATÍPICOS 
# ----------------------------------------------------------------------------------

# Se pueden ver en el diagrama de boxplot:
datos_atipicos <- data.frame(
  Pais = c("Luxemburgo", "Singapur", "Catar", "Irlanda",
           "Noruega", "Suiza", "Brunei"),
  PIB_per_capita = c(132724.750, 120678.340, 113160.980,
                     96205.800, 90772.900, 81694.630,
                     80228.160)
)


print(datos_atipicos)

print(resultados, row.names = FALSE) #Otra ejecución para que se vea

print(tabla_frecuencias, row.names = FALSE) 


#---------------------------------------------------------------------------------------------------------------
# CONSEGUIMOS LOS OTROS DATOS(ALCOHOL,TEMPERATURA):
#---------------------------------------------------------------------------------

#OBTENEMOS EL RESTO DE LA TABLA
datos <- read.csv2("datos_limpios_alcohol_temperatura.csv")

#Limpiamos los datos
datos$X <- NULL




df <- df[df$code %in% datos$Codigo, ]
datos <- datos[datos$Codigo %in% df$code, ]

pos <- match(datos$Codigo, df$code)
datos$PIB <- df$PIB[pos]

datos <- na.omit(datos)
PIB<-datos$PIB 

Temperatura <- datos$Temperatura
Alcohol     <- datos$Alcohol

# ------------------------------------------------------------------------------
# 4. REGRESIÓN BIDIMENSIONAL: ALCOHOL FRENTE A TEMPERATURA (Punto 6)
# ------------------------------------------------------------------------------
# Variable independiente (x): PIB per cápita
# Variable dependiente   (y): Alcohol (litros per cápita)

# Ajustar el modelo de regresión lineal simple con lm() 
(lmAP <- lm(Alcohol ~ PIB))

# Extraer los coeficientes a1 (ordenada en el origen) y b1 (pendiente)
lmAP$coefficients
(a1 <- lmAP$coefficients[1])
(b1 <- lmAP$coefficients[2])

# Resumen completo del modelo (incluye R^2: Multiple R-squared)
summary(lmAP)

# Coeficiente de correlación lineal de Pearson (Práctica 2)

cor(datos$PIB, datos$Alcohol, use = "complete.obs")


# Predicciones de ejemplo con la recta de regresión (Práctica 2)
# Ejemplo: consumo estimado de alcohol para países con 10 °C, 15 °C y 25 °C
predict(lmAP, newdata = data.frame(PIB = c(10, 15, 25)))


plot(PIB, Alcohol,
     main = "Relacion entre PIB per capita y consumo de alcohol",
     xlab = "PIB per capita",
     ylab = "Consumo de alcohol per capita",
     pch = 19,
     col = "blue")



abline(lmAP, col = "red", lwd = 2)



#------------------------------------------------------------------------
# REGRESION MULTIPLE:
#.................................................


modelo <- lm(Alcohol ~ PIB + Temperatura)
summary(modelo)







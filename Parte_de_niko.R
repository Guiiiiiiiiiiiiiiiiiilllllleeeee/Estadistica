# ==============================================================================
# ANÁLISIS ESTADÍSTICO: CONSUMO DE ALCOHOL Y TEMPERATURA MEDIA ANUAL (2019)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. PREPARACIÓN Y LIMPIEZA DE DATOS (Puntos 1, 2 y 3)
# Justificación de variables, fuentes y muestra (2019):
# - Variables cuantitativas seleccionadas: consumo de alcohol per cápita
#   (Alcohol), temperatura media anual en °C (Temperatura) y PIB per cápita
#   (PIB), todas referidas al año 2019 para mantener homogeneidad temporal.
# - Fuente: tabla_datos_limpiada.csv, que ya contiene las tres variables.
# - Limpieza: se filtran valores ausentes para que todos los análisis compartan
#   la misma muestra de países completos.
# ------------------------------------------------------------------------------
# Fijar el directorio de trabajo donde está el CSV (con barras normales /):
# setwd("C:/ruta/a/tu/carpeta")

# Lectura del fichero CSV en formato con separador ";" y decimal ","
# (Si lo pegas directamente desde el texto sin archivo, puedes usar read.csv2(text = "..."))
datos <- read.csv2("tabla_datos_limpiada.csv", stringsAsFactors = FALSE)

# Asegurar que las columnas numéricas sean de tipo numeric
datos$Temperatura <- as.numeric(datos$Temperatura)
datos$Alcohol     <- as.numeric(datos$Alcohol)
datos$PIB         <- as.numeric(datos$PIB)

# Eliminar las filas con valores faltantes (NA) en las variables de análisis
datos <- na.omit(datos[, c("Pais", "Codigo", "Temperatura", "Alcohol", "PIB")])

# Guardar el conjunto de datos limpio (opcional) y visualizarlo
write.csv2(datos, "datos_limpios_alcohol_temperatura.csv", row.names = FALSE)
# View(datos)

# Extraer las tres variables de la misma muestra
Temperatura <- datos$Temperatura
Alcohol     <- datos$Alcohol
PIB         <- datos$PIB

# Comprobar tamaño de la muestra
n <- nrow(datos)
cat("Número de países:", n, "\n")

# Comprobar que hay al menos 30 países
if (n < 30) {
  stop("No hay suficientes países para realizar el estudio")
}


# ------------------------------------------------------------------------------
# 2. ANÁLISIS ESTADÍSTICO UNIDIMENSIONAL: CONSUMO DE ALCOHOL (Punto 4)
# ------------------------------------------------------------------------------
# Resumen general (mínimo, Q1, mediana, media, Q3 y máximo)
summary(Alcohol)

# Medidas de posición
media_alc   <- mean(Alcohol, na.rm = TRUE)
mediana_alc <- median(Alcohol, na.rm = TRUE)
cuart_alc   <- quantile(Alcohol, probs = c(0.25, 0.50, 0.75), na.rm = TRUE)
min_alc     <- min(Alcohol, na.rm = TRUE)
max_alc     <- max(Alcohol, na.rm = TRUE)

# Medidas de dispersión (cuasi y poblacionales según Práctica 1 Parte 1)
rango_alc    <- max_alc - min_alc
iqr_alc      <- IQR(Alcohol, na.rm = TRUE)
cuasivar_alc <- var(Alcohol, na.rm = TRUE)
cuasidt_alc  <- sd(Alcohol, na.rm = TRUE)
var_alc      <- ((n - 1) / n) * cuasivar_alc
dt_alc       <- sqrt(var_alc)
CV_alc       <- dt_alc / media_alc

# Mostrar medidas de alcohol
media_alc; mediana_alc; cuart_alc; min_alc; max_alc
rango_alc; iqr_alc; cuasivar_alc; cuasidt_alc; var_alc; dt_alc; CV_alc

# Países con valores máximo y mínimo en consumo de alcohol
datos[Alcohol == max(Alcohol), ]
datos[Alcohol == min(Alcohol), ]

# Agrupación en k = 5 intervalos y tabla de frecuencias (Práctica 1 Parte 2)
k_alc <- 5
A_alc <- diff(range(Alcohol)) / k_alc
L1_alc <- min(Alcohol)
L_alc <- L1_alc + A_alc * (0:k_alc)
marcas_alc <- (L_alc[1:k_alc] + L_alc[1:k_alc + 1]) / 2
alc_agrupada <- cut(Alcohol, breaks = L_alc, right = FALSE, include.lowest = TRUE)
fabs_alc <- table(alc_agrupada)
frel_alc <- prop.table(fabs_alc)
fi_alc  <- as.numeric(fabs_alc)
fri_alc <- as.numeric(frel_alc)
Fi_alc  <- cumsum(fi_alc)
Fri_alc <- cumsum(fri_alc)

tabla_alc <- data.frame(
  Intervalo   = levels(alc_agrupada),
  Marca_Clase = round(marcas_alc, 2),
  fi          = fi_alc,
  fri         = round(fri_alc, 4),
  Fi          = Fi_alc,
  Fri         = round(Fri_alc, 4)
)

print(tabla_alc, row.names = FALSE)
fabs_alc
frel_alc


# ------------------------------------------------------------------------------
# 3. ANÁLISIS ESTADÍSTICO UNIDIMENSIONAL: TEMPERATURA MEDIA ANUAL (Punto 5)
# ------------------------------------------------------------------------------
# Resumen general
summary(Temperatura)

# Medidas de posición
media_temp   <- mean(Temperatura, na.rm = TRUE)
mediana_temp <- median(Temperatura, na.rm = TRUE)
cuart_temp   <- quantile(Temperatura, probs = c(0.25, 0.50, 0.75), na.rm = TRUE)
min_temp     <- min(Temperatura, na.rm = TRUE)
max_temp     <- max(Temperatura, na.rm = TRUE)

# Medidas de dispersión (cuasi y poblacionales según Práctica 1 Parte 1)
rango_temp    <- max_temp - min_temp
iqr_temp      <- IQR(Temperatura, na.rm = TRUE)
cuasivar_temp <- var(Temperatura, na.rm = TRUE)
cuasidt_temp  <- sd(Temperatura, na.rm = TRUE)
var_temp      <- ((n - 1) / n) * cuasivar_temp
dt_temp       <- sqrt(var_temp)
CV_temp       <- dt_temp / media_temp

# Mostrar medidas de temperatura
media_temp; mediana_temp; cuart_temp; min_temp; max_temp
rango_temp; iqr_temp; cuasivar_temp; cuasidt_temp; var_temp; dt_temp; CV_temp

# Países con valores máximo y mínimo en temperatura
datos[Temperatura == max(Temperatura), ]
datos[Temperatura == min(Temperatura), ]

# Agrupación en k = 5 intervalos y tabla de frecuencias (Práctica 1 Parte 2)
k_temp <- 5
A_temp <- diff(range(Temperatura)) / k_temp
L1_temp <- min(Temperatura)
L_temp <- L1_temp + A_temp * (0:k_temp)
marcas_temp <- (L_temp[1:k_temp] + L_temp[1:k_temp + 1]) / 2
temp_agrupada <- cut(Temperatura, breaks = L_temp, right = FALSE, include.lowest = TRUE)
fabs_temp <- table(temp_agrupada)
frel_temp <- prop.table(fabs_temp)
fi_temp  <- as.numeric(fabs_temp)
fri_temp <- as.numeric(frel_temp)
Fi_temp  <- cumsum(fi_temp)
Fri_temp <- cumsum(fri_temp)

tabla_temp <- data.frame(
  Intervalo   = levels(temp_agrupada),
  Marca_Clase = round(marcas_temp, 2),
  fi          = fi_temp,
  fri         = round(fri_temp, 4),
  Fi          = Fi_temp,
  Fri         = round(Fri_temp, 4)
)

print(tabla_temp, row.names = FALSE)
fabs_temp
frel_temp


# ------------------------------------------------------------------------------
# 4. REGRESIÓN BIDIMENSIONAL: ALCOHOL FRENTE A TEMPERATURA (Punto 6)
# ------------------------------------------------------------------------------
# Variable independiente (x): Temperatura (°C)
# Variable dependiente   (y): Alcohol (litros per cápita)

# Ajustar el modelo de regresión lineal simple con lm() (Práctica 2)
# Justificación de los pares en regresión lineal simple:
# - Se estudia el consumo de alcohol per cápita (Alcohol) como variable
#   dependiente (y) frente a cada variable explicativa por separado (x):
#   1) Alcohol ~ Temperatura: permite evaluar si el clima/temperatura media
#      se asocia linealmente con los patrones de consumo de alcohol.
#   2) Alcohol ~ PIB: permite evaluar si el nivel de renta/desarrollo
#      económico se asocia linealmente con el consumo de alcohol per cápita.
# - Se mantiene Alcohol como variable respuesta en ambos pares porque el foco
#   del estudio es explicar o predecir el consumo de alcohol a partir de
#   factores climáticos y económicos, analizando primero el efecto simple de
#   cada predictor antes de combinarlos.
(lmAT <- lm(Alcohol ~ Temperatura))

# Extraer los coeficientes a1 (ordenada en el origen) y b1 (pendiente)
lmAT$coefficients
(a1 <- lmAT$coefficients[1])
(b1 <- lmAT$coefficients[2])

# Resumen completo del modelo (incluye R^2: Multiple R-squared)
summary(lmAT)

# Coeficiente de correlación lineal de Pearson (Práctica 2)
cor(Temperatura, Alcohol)

# Predicciones de ejemplo con la recta de regresión (Práctica 2)
# Ejemplo: consumo estimado de alcohol para países con 10 °C, 15 °C y 25 °C
predict(lmAT, newdata = data.frame(Temperatura = c(10, 15, 25)))


# ------------------------------------------------------------------------------
# 5. GRÁFICOS CORRESPONDIENTES (Punto 7)
# ------------------------------------------------------------------------------
# Gráfico 1: Histograma y diagrama de caja y bigotes del Consumo de Alcohol
par(mfrow = c(1, 2))
hist(Alcohol, breaks = L_alc, right = FALSE, col = "lightblue",
     main = "Histograma: Consumo de Alcohol",
     xlab = "Litros de alcohol puro per cápita (2019)", ylab = "Frecuencia")
boxplot(Alcohol, xlab = "Alcohol (litros per cápita)",
        main = "Cajas y bigotes: Alcohol", range = 1.5)
par(mfrow = c(1, 1))

# Gráfico 2: Histograma y diagrama de caja y bigotes de la Temperatura Media
par(mfrow = c(1, 2))
hist(Temperatura, breaks = L_temp, right = FALSE, col = "orange",
     main = "Histograma: Temperatura Media",
     xlab = "Temperatura media anual (°C, 2019)", ylab = "Frecuencia")
boxplot(Temperatura, xlab = "Temperatura (°C)",
        main = "Cajas y bigotes: Temperatura", range = 1.5)
par(mfrow = c(1, 1))

# Gráfico 3: Diagrama de dispersión y recta de regresión lineal (Práctica 2)
plot(Temperatura, Alcohol, pch = "+", cex = 1.5,
     main = "Regresión lineal: Alcohol frente a Temperatura",
     xlab = "Temperatura media anual (°C)",
     ylab = "Consumo de alcohol per cápita (litros)")
abline(lmAT, col = "blue", lwd = 2)

#-------------------------------------------------------------------
# ANÁLISIS ESTADÍSTICO DEL PIB (2019)
#-------------------------------------------------------------------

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
cortes <- seq(min(PIB), max(PIB), length.out = k + 1)

# Agrupación en intervalos
intervalos <- cut(PIB, breaks = cortes, include.lowest = FALSE)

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

par(mfrow = c(1, 2))# Codigo para que se vea las dos tablas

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
# Justificación de los modelos bidimensionales:
# Se toma el consumo de alcohol per cápita (Alcohol) como variable dependiente (y)
# en ambos pares porque el objetivo del estudio es analizar qué factores (temperatura
# media anual y PIB per cápita) ayudan a explicar o predecir el consumo de alcohol.
# Por ello se estudian los pares Alcohol ~ Temperatura y Alcohol ~ PIB, sin
# necesidad de invertir los papeles ni añadir pares secundarios no orientados al
# objetivo principal (salvo que se desee explorar relaciones complementarias).


par(mfrow = c(1, 1)) 

print(resultados, row.names = FALSE) #Otra ejecución para que se vea

print(tabla_frecuencias, row.names = FALSE) 


# Los valores atípicos se identifican en la misma muestra de países
# Cuartiles y rango intercuartílico (Práctica 1 - Parte 1)
cuart_pib <- quantile(PIB, probs = c(0.25, 0.75), na.rm = TRUE)
q1_pib <- cuart_pib[1]
q3_pib <- cuart_pib[2]
iqr_pib <- IQR(PIB, na.rm = TRUE)

# Límites de Tukey (Práctica 1 - Parte 2, pág. 12)
lim_inf <- q1_pib - 1.5 * iqr_pib
lim_sup <- q3_pib + 1.5 * iqr_pib

# Valores atípicos numéricos del PIB
atipicos_pib <- PIB[PIB < lim_inf | PIB > lim_sup]
atipicos_pib

# Mostrar países y valores de PIB correspondientes
datos[datos$PIB < lim_inf | datos$PIB > lim_sup, c("Pais", "PIB")]

# ------------------------------------------------------------------------------
# 5. REGRESIÓN BIDIMENSIONAL: ALCOHOL FRENTE A PIB (Punto 6)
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
# Ejemplo: consumo estimado de alcohol para países con 15000, 30000, 60000
predict(lmAP, newdata = data.frame(PIB = c(15000, 30000, 60000)))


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

# Justificación de la variable dependiente en regresión múltiple:
# - Variable dependiente (y): Alcohol (consumo de alcohol per cápita).
# - Variables independientes (x1, x2): PIB y Temperatura.
# - Argumento: se elige Alcohol como variable respuesta porque se busca
#   explicar y predecir de forma conjunta cómo influyen simultáneamente el
#   nivel económico (PIB) y la temperatura media anual (Temperatura) en el
#   consumo de alcohol, controlando el efecto de una variable cuando varía la
#   otra. Además, el PIB y la temperatura son variables conte xtuales/exógenas
#   frente al indicador de consumo que queremos modelar.
modelo <- lm(Alcohol ~ PIB + Temperatura)
summary(modelo)

# Comprobaciones finales: todas las variables usan los mismos países
length(Alcohol)
length(Temperatura)
length(PIB)
colSums(is.na(datos))
nrow(datos)


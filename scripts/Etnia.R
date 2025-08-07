library(haven)
library(dplyr)
library(tidyr)
library(ggplot2)
library(vcd)

remove(list=ls())

#################################### 2019

X2019 <- read_dta("2019.dta") 

#Ver etiquetas de partidos
unique(X2019$etid)

X2019_1 <- X2019 %>% select(colorr, etid, vb11, vb3n)

# Filtar datos
frecuencias <- table(X2019_1$etid)

porcentajes <- prop.table(frecuencias) * 100

resultados <- data.frame(
  Categoria = names(porcentajes),
  Porcentaje = round(as.numeric(porcentajes), 2)
)

######### % de mestizos que votaron por AMLO

# Filtrar la base de datos para quienes tienen etid == 2
filtro <- X2019_1$etid == 2 & !is.na(X2019_1$etid)

# Contar el total de personas con etid == 2
total_mestizos <- sum(filtro)

# Contar cuántos votaron por 101 en vbn3
voto_amlo <- sum(X2019_1$vb3n[filtro] == 101, na.rm = TRUE)

# Calcular el porcentaje
porcentaje_amlo <- (voto_amlo / total_mestizos) * 100

# Mostrar resultado
cat("El porcentaje de personas con etid = 2 que votaron por AMLO (101) es:", round(porcentaje_amlo, 2), "%\n")


######### % de blancos que votaron por AMLO

# Filtrar la base de datos para quienes tienen etid == 2
filtro2 <- X2019_1$etid == 1 & !is.na(X2019_1$etid)

# Contar el total de personas con etid == 2
total_blancos <- sum(filtro)

# Contar cuántos votaron por 101 en vbn3
voto_amlo_blancos <- sum(X2019_1$vb3n[filtro] == 101, na.rm = TRUE)

# Calcular el porcentaje
votos_blancos <- (voto_amlo_blancos / total_blancos) * 100

# Mostrar resultado
cat("El porcentaje de personas con etid = 1 que votaron por AMLO (101) es:", round(votos_blancos, 1), "%\n")



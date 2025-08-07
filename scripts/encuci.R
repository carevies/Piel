# VII - Partido / 7_13 = Votado | 7_13a = Preferencia
# X - Característica / 10_12 = Color de Piel | 10_14 = Ingresos

library(readr) 
library(haven)
library(dplyr)
library(tidyr)
library(ggplot2)

rm(list = ls())

# Cargar las bases de datos
modulo10 <- read.csv("~/Documents/OneDrive - Universitat de Barcelona/Documents/Piel/conjunto_de_datos_ENCUCI2020_csv/conjunto_de_datos_ENCUCI_2020_SEC_9_10/conjunto_de_datos/conjunto_de_datos_ENCUCI_2020_SEC_9_10.csv", encoding = "latin1")
modulo7 <- read.csv("~/Documents/OneDrive - Universitat de Barcelona/Documents/Piel/conjunto_de_datos_ENCUCI2020_csv/conjunto_de_datos_ENCUCI_2020_SEC_6_7_8/conjunto_de_datos/conjunto_de_datos_ENCUCI_2020_SEC_6_7_8.csv", encoding = "latin1")


#Unir bases de datos 
tabla <- modulo7 %>%
  select(ID_PER, AP7_13, AP7_13A) %>%  # Seleccionamos solo las columnas necesarias
  inner_join(
    modulo10 %>% select(ID_PER, AP10_12, AP10_14),  
    by = "ID_PER"  # Especificamos las claves de unión
  )

color_partido <- tabla %>%
  mutate(AP7_13_unificado = coalesce(AP7_13, AP7_13A))  # Agrega la nueva columna sin eliminar nada

######## Preferencia partidaria por color de piel

# Filtrar valores válidos de AP7_13_unificado
sin_perdidos <- color_partido %>%
  filter(!AP7_13_unificado %in% c(9, 99))  

# Calcular el porcentaje de apoyo por partido dentro de cada color de piel
porcentaje_apoyo <- sin_perdidos %>%
  group_by(AP10_12, AP7_13_unificado) %>%  
  summarise(n = n(), .groups = "drop") %>%
  mutate(porcentaje = (n / sum(n)) * 100) %>%
  arrange(AP10_12, AP7_13_unificado)

########## Preferencia partidaria por ingresos

# Filtrar los valores válidos de AP7_13_unificado y AP10_14
tabla_filtrada_ingresos <- color_partido %>%
  filter(!AP7_13_unificado %in% c(9, 99) & !AP10_14 %in% c(7, 8, 9))  

# Calcular el porcentaje de apoyo por partido dentro de cada nivel de ingresos
porcentaje_apoyo_ingresos <- tabla_filtrada_ingresos %>%
  group_by(AP10_14, AP7_13_unificado) %>%  
  summarise(n = n(), .groups = "drop") %>%
  mutate(porcentaje = (n / sum(n)) * 100) %>%
  arrange(AP10_14, AP7_13_unificado)

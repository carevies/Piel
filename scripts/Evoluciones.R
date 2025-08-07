
library(haven)
library(dplyr)
library(tidyr)
library(ggplot2)
library(vcd)

remove(list=ls())

# Cargar las bases de datos
X2010 <- read_dta("2010.dta") 
X2012 <- read_dta("2012.dta") 
X2014 <- read_dta("2014.dta") 
X2017 <- read_dta("2017.dta") 
X2019 <- read_dta("2019.dta") 
X2023 <- read_dta("2023.dta")

# Crear lista de bases de datos con sus respectivos años
lista_bases <- list(
  "2010" = X2010,
  "2012" = X2012,
  "2014" = X2014,
  "2017" = X2017,
  "2019" = X2019,
  "2023" = X2023
)

# Unir todas las bases de datos en un solo data frame con la variable etid
etnicidad <- bind_rows(lapply(names(lista_bases), function(año) {
  lista_bases[[año]] %>% 
    select(etid) %>% 
    mutate(year = as.integer(año))  # Agregar columna con el año
}))

# Ver resultado
head(etnicidad)

# Calcular el porcentaje de cada valor de etid por año
evolución <- etnicidad %>%
  group_by(year, etid) %>%
  summarise(count = n(), .groups = "drop") %>%
  mutate(percentage = round((count / sum(count)) * 100, 2)) %>%
  complete(etid = 1:7, fill = list(count = 0, percentage = 0))  # Asegurar que estén todos los valores de etid

# Ver resultado
print(evolución)

library(haven)
library(dplyr)
library(tidyr)

#################################### 2010

X2010 <- read_dta("2010.dta") 

#Ver etiquetas de partidos
unique(X2010$vb11)

#Filtrar columnas solo color de piel y apoyo partidario
X2010_filtrada <- X2010 %>% select(colorr, vb11)

#Eliminar valores perdidos
X2010_filtrada <- X2010_filtrada %>%
  filter(!vb11 %in% c(77, 88, 98, 99, NA)) %>%  # Filtra los valores nulos de vb11
  mutate(tono_de_piel = case_when(
    colorr %in% 1:3 ~ "clara",   # Agrupa valores 1-3 en "clara"
    colorr %in% 4:5 ~ "morena",  # Agrupa valores 4-5 en "morena"
    colorr >= 6 ~ "oscura",      # Agrupa valores 6+ en "oscura"
    is.na(colorr) ~ NA_character_  # Mantiene los NA
  )) %>%
  select(-colorr)  # Elimina la columna colorr original

p_2010 <- X2010_filtrada %>%
  filter(vb11 %in% 101:109) %>%  # Filtra solo los valores de vb11 entre 101 y 109
  mutate(vb11 = as.integer(vb11)) %>%  # Convierte vb11 a tipo numérico (si no lo es ya)
  group_by(tono_de_piel, vb11) %>%  # Agrupa por tono y valor de vb11
  summarise(count = n(), .groups = 'drop') %>%  # Cuenta la cantidad de registros por grupo
  group_by(tono_de_piel) %>%  # Vuelve a agrupar por tono para calcular el porcentaje
  mutate(porcentage = count / sum(count) * 100,  # Calcula el porcentaje dentro de cada grupo
         vb11_label = recode(vb11,   # Renombra los valores de vb11
                             `101` = "PAN",
                             `102` = "PRI",
                             `103` = "PRD",
                             `104` = "PVEM",
                             `105` = "PT",
                             `106` = "PANAL",
                             `108` = "Convergencia"))  # Renombra "108" a "Convergencia"

########################################## 2014

X2023 <- read_dta("2023.dta") 

#Ver etiquetas de partidos
unique(X2023$vb11)


########################################## 2017
X2017 <- read_dta("2017.dta") 

#Ver etiquetas de partidos
unique(X2017$vb11)

#Filtrar columnas solo color de piel y apoyo partidario
X2017_filtrada <- X2017 %>% select(colorr, vb11)

#Eliminar valores perdidos
X2017_filtrada <- X2017_filtrada %>%
  filter(!vb11 %in% NA) %>%  # Filtra los valores nulos de vb11
  mutate(tono_de_piel = case_when(
    colorr %in% 1:3 ~ "clara",   # Agrupa valores 1-3 en "clara"
    colorr %in% 4:5 ~ "morena",  # Agrupa valores 4-5 en "morena"
    colorr >= 6 ~ "oscura",      # Agrupa valores 6+ en "oscura"
    is.na(colorr) ~ NA_character_  # Mantiene los NA
  )) %>%
  select(-colorr)  # Elimina la columna colorr original


p_2017 <- X2017_filtrada %>%
  filter(vb11 %in% 101:109) %>%  # Filtra solo los valores de vb11 entre 101 y 109
  mutate(vb11 = as.integer(vb11)) %>%  # Convierte vb11 a tipo numérico (si no lo es ya)
  group_by(tono_de_piel, vb11) %>%  # Agrupa por tono y valor de vb11
  summarise(count = n(), .groups = 'drop') %>%  # Cuenta la cantidad de registros por grupo
  group_by(tono_de_piel) %>%  # Vuelve a agrupar por tono para calcular el porcentaje
  mutate(porcentage = count / sum(count) * 100,  # Calcula el porcentaje dentro de cada grupo
         vb11_label = recode(vb11,   # Renombra los valores de vb11
                             `101` = "PAN",
                             `102` = "PRI",
                             `103` = "PRD",
                             `104` = "PVEM",
                             `105` = "PT",
                             `108` = "MC",
                             `109` = "MORENA",))  # Renombra "108" a "Convergencia"


########################################## 2019

X2019 <- read_dta("2019.dta") 

#Ver etiquetas de partidos
unique(X2019$vb11)

#Filtrar columnas solo color de piel y apoyo partidario
X2019_filtrada <- X2019 %>% select(colorr, vb11)

#Eliminar valores perdidos
X2019_filtrada <- X2019_filtrada %>%
  filter(!vb11 %in% NA) %>%  # Filtra los valores nulos de vb11
  mutate(tono_de_piel = case_when(
    colorr %in% 1:3 ~ "clara",   # Agrupa valores 1-3 en "clara"
    colorr %in% 4:5 ~ "morena",  # Agrupa valores 4-5 en "morena"
    colorr >= 6 ~ "oscura",      # Agrupa valores 6+ en "oscura"
    is.na(colorr) ~ NA_character_  # Mantiene los NA
  )) %>%
  select(-colorr)  # Elimina la columna colorr original


p_2019 <- X2019_filtrada %>%
  filter(vb11 %in% 101:109) %>%  # Filtra solo los valores de vb11 entre 101 y 109
  mutate(vb11 = as.integer(vb11)) %>%  # Convierte vb11 a tipo numérico (si no lo es ya)
  group_by(tono_de_piel, vb11) %>%  # Agrupa por tono y valor de vb11
  summarise(count = n(), .groups = 'drop') %>%  # Cuenta la cantidad de registros por grupo
  group_by(tono_de_piel) %>%  # Vuelve a agrupar por tono para calcular el porcentaje
  mutate(porcentage = count / sum(count) * 100,  # Calcula el porcentaje dentro de cada grupo
         vb11_label = recode(vb11,   # Renombra los valores de vb11
                             `101` = "PAN",
                             `102` = "PRI",
                             `103` = "PRD",
                             `104` = "PVEM",
                             `105` = "PT",
                             `106` = "PANAL",
                             `108` = "MC",
                             `109` = "MORENA",))  # Renombra "108" a "Convergencia"

# Muestra los resultados
p_2019

########################################## 2023

X2014 <- read_dta("2014.dta") 

#Ver etiquetas de partidos
unique(X2014$vb11)

#Filtrar columnas solo color de piel y apoyo partidario
X2023_filtrada <- X2023 %>% select(colorr, vb11)

#Eliminar valores perdidos
X2023_filtrada <- X2023_filtrada %>%
  filter(!vb11 %in% NA) %>%  # Filtra los valores nulos de vb11
  mutate(tono_de_piel = case_when(
    colorr %in% 1:3 ~ "clara",   # Agrupa valores 1-3 en "clara"
    colorr %in% 4:5 ~ "morena",  # Agrupa valores 4-5 en "morena"
    colorr >= 6 ~ "oscura",      # Agrupa valores 6+ en "oscura"
    is.na(colorr) ~ NA_character_  # Mantiene los NA
  )) %>%
  select(-colorr)  # Elimina la columna colorr original


p_2023 <- X2023_filtrada %>%
  filter(vb11 %in% 101:109) %>%  # Filtra solo los valores de vb11 entre 101 y 109
  mutate(vb11 = as.integer(vb11)) %>%  # Convierte vb11 a tipo numérico (si no lo es ya)
  group_by(tono_de_piel, vb11) %>%  # Agrupa por tono y valor de vb11
  summarise(count = n(), .groups = 'drop') %>%  # Cuenta la cantidad de registros por grupo
  group_by(tono_de_piel) %>%  # Vuelve a agrupar por tono para calcular el porcentaje
  mutate(porcentage = count / sum(count) * 100,  # Calcula el porcentaje dentro de cada grupo
         vb11_label = recode(vb11,   # Renombra los valores de vb11
                             `101` = "PAN",
                             `102` = "PRI",
                             `103` = "PRD",
                             `104` = "PVEM",
                             `105` = "PT",
                             `106` = "MC",
                             `107` = "MORENA"))  # Renombra "108" a "Convergencia"

# Muestra los resultados
percentages

########################## 2019

#Organizar por color de piel
X2010_filtrada <- X2010_filtrada %>%
  filter(colorr %in% 1:11) %>%
  arrange(colorr)

# Calcular el porcentaje de respuestas 101 a 108 en vb11 para cada colorr
totales_colorr <- X2010_filtrada %>%
  group_by(colorr) %>%
  summarise(total_respuestas = n())

# Contar cuántas veces aparece cada valor de "vb11" (101-108) en cada "colorr"
distribucion_vb11 <- X2010 %>%
  filter(vb11 %in% 101:108) %>%
  group_by(colorr, vb11) %>%
  summarise(frecuencia = n(), .groups = "drop") %>%
  right_join(totales_colorr, by = "colorr") %>%
  replace_na(list(frecuencia = 0)) %>%  # Rellenar con 0 si no había respuestas para un vb11
  mutate(porcentaje = (frecuencia / total_respuestas) * 100)

#Organizar resultados
resultados <- distribucion_vb11 %>%
  select(colorr, vb11, porcentaje) %>%
  pivot_wider(names_from = vb11, values_from = porcentaje, names_prefix = "vb11_")

################# Por año

# Cargar las bases de datos
X2010 <- read_dta("2010.dta") 
X2012 <- read_dta("2012.dta") 
X2014 <- read_dta("2014.dta") 
X2017 <- read_dta("2017.dta") 
X2019 <- read_dta("2019.dta") 
X2023 <- read_dta("2023.dta")

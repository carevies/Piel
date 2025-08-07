
library(haven)
library(dplyr)
library(tidyr)
library(ggplot2)
library(vcd) # Para V de Cramer

#################################### 2010

X2010 <- read_dta("2010.dta") 

#Ver etiquetas de partidos
unique(X2010$vb3)

#Filtrar columnas solo color de piel y apoyo partidario
X2010_2 <- X2010 %>% select(colorr, etid, vb11, vb3)

X2010_2 <- X2010_2 %>%
  filter(!vb3 %in% c(00, 77, 88, 98, 99, NA)) %>%  # Filtra los valores nulos de vb11
  mutate(tono_de_piel = case_when(
    colorr %in% 1:3 ~ "1",   # Agrupa valores 1-3 en "clara"
    colorr %in% 4:5 ~ "2",  # Agrupa valores 4-5 en "morena"
    colorr >= 6 ~ "3",      # Agrupa valores 6+ en "oscura"
    is.na(colorr) ~ NA_character_  # Mantiene los NA
  )) %>%
  select(-colorr)  # Elimina la columna colorr original

p_2010_2 <- X2010_2 %>%
  filter(vb3 %in% 101:105) %>%  # Filtra solo los valores de vb11 entre 101 y 109
  mutate(vb3 = as.integer(vb3)) %>%  # Convierte vb11 a tipo numérico (si no lo es ya)
  group_by(tono_de_piel, vb3) %>%  # Agrupa por tono y valor de vb11
  summarise(count = n(), .groups = 'drop') %>%  # Cuenta la cantidad de registros por grupo
  group_by(tono_de_piel) %>%  # Vuelve a agrupar por tono para calcular el porcentaje
  mutate(porcentage = count / sum(count) * 100,  # Calcula el porcentaje dentro de cada grupo
         vb3n_label = recode(vb3,   # Renombra los valores de vb11
                             `101` = "Felipe Calderon",
                             `102` = "Roberto Madrazo",
                             `103` = "Andrés Manuel",
                             `104` = "Roberto Campa",
                             `105` = "Patricia Mercado"))  # Renombra "108" a "Convergencia"

#################################### 2014

X2014 <- read_dta("2014.dta") 

#Ver etiquetas de partidos
unique(X2014$vb3n)

#Filtrar columnas solo color de piel y apoyo partidario
X2014_2 <- X2014 %>% select(colorr, etid, vb11, vb3n)

X2014_2 <- X2014_2 %>%
  filter(!vb3n %in% c(00, 97, 88, 98, 99, 177, NA)) %>%  # Filtra los valores nulos de vb11
  mutate(tono_de_piel = case_when(
    colorr %in% 1:3 ~ "1",   # Agrupa valores 1-3 en "clara"
    colorr %in% 4:5 ~ "2",  # Agrupa valores 4-5 en "morena"
    colorr >= 6 ~ "3",      # Agrupa valores 6+ en "oscura"
    is.na(colorr) ~ NA_character_  # Mantiene los NA
  )) %>%
  select(-colorr)  # Elimina la columna colorr original

p_2014_2 <- X2014_2 %>%
  filter(vb3n %in% 101:105) %>%  # Filtra solo los valores de vb11 entre 101 y 109
  mutate(vb3n = as.integer(vb3n)) %>%  # Convierte vb11 a tipo numérico (si no lo es ya)
  group_by(tono_de_piel, vb3n) %>%  # Agrupa por tono y valor de vb11
  summarise(count = n(), .groups = 'drop') %>%  # Cuenta la cantidad de registros por grupo
  group_by(tono_de_piel) %>%  # Vuelve a agrupar por tono para calcular el porcentaje
  mutate(porcentage = count / sum(count) * 100,  # Calcula el porcentaje dentro de cada grupo
         vb3n_label = recode(vb3n,   # Renombra los valores de vb11
                            `101` = "Enrique Peña",
                            `102` = "Andrés Manuel",
                            `103` = "Josefina Vázquez",
                            `104` = "Gabriel Quadri"))  # Renombra "108" a "Convergencia"

#################################### 2019

X2019 <- read_dta("2019.dta") 

#Ver etiquetas de partidos
unique(X2019$vb3n)

#Filtrar columnas solo color de piel y apoyo partidario
X2019_2 <- X2019 %>% select(colorr, etid, vb11, vb3n)

X2019_2 <- X2019_2 %>%
  filter(!vb3n %in% c(00, 97, 88, 98, 99, 177, NA)) %>%  # Filtra los valores nulos de vb11
  mutate(tono_de_piel = case_when(
    colorr %in% 1:3 ~ "clara",   # Agrupa valores 1-3 en "clara"
    colorr %in% 4:5 ~ "morena",  # Agrupa valores 4-5 en "morena"
    colorr >= 6 ~ "oscura",      # Agrupa valores 6+ en "oscura"
    is.na(colorr) ~ NA_character_  # Mantiene los NA
  )) %>%
  select(-colorr)  # Elimina la columna colorr original

p_2019_2 <- X2019_2 %>%
  filter(vb3n %in% 101:105) %>%  # Filtra solo los valores de vb11 entre 101 y 109
  mutate(vb3n = as.integer(vb3n)) %>%  # Convierte vb11 a tipo numérico (si no lo es ya)
  group_by(tono_de_piel, vb3n) %>%  # Agrupa por tono y valor de vb11
  summarise(count = n(), .groups = 'drop') %>%  # Cuenta la cantidad de registros por grupo
  group_by(tono_de_piel) %>%  # Vuelve a agrupar por tono para calcular el porcentaje
  mutate(porcentage = count / sum(count) * 100,  # Calcula el porcentaje dentro de cada grupo
         vb3n_label = recode(vb3n,   # Renombra los valores de vb11
                             `101` = "Andrés Manuel",
                             `102` = "Ricardo Anaya",
                             `103` = "Anotnio Meade",
                             `104` = "El Bronco"))  # Renombra "108" a "Convergencia"

############ Probabilida de votar por AMLO siendo moreno

##### Porgentaje general el voto por AMLO 2019

# Filtrar datos válidos (excluir valores perdidos)
X2019_2_clean <- X2019_2 %>%
  filter(!vb3n %in% c(00, 97, 88, 98, 99, 177) & !is.na(vb3n))

# Calcular el porcentaje de quienes tienen vb3 == 102
porcentaje_101 <- X2019_2_clean %>%
  summarise(porcentaje = sum(vb3n == 101) / n() * 100)

# Mostrar el resultado
porcentaje_101

###################### Fortaleza estadística 


# Crear un dataframe con los datos
df <- data.frame(
  tono_de_piel = c("clara", "morena", "oscura"),
  voto_amlo = c(199, 373, 214),  # Personas que votaron por AMLO
  total = c(199/0.7453, 373/0.8382, 214/0.8136)  # Total de personas por tono
)

# Calcular quienes NO votaron por AMLO
df$voto_no_amlo <- df$total - df$voto_amlo

# Crear una tabla de contingencia
tabla <- as.matrix(df[, c("voto_amlo", "voto_no_amlo")])
rownames(tabla) <- df$tono_de_piel

# Prueba de independencia Chi-cuadrado
chi_test <- chisq.test(tabla)

# Calcular V de Cramer
v_cramer <- assocstats(tabla)$cramer

# Mostrar resultados
print(chi_test)
print(paste("V de Cramer:", round(v_cramer, 3)))

# Regresión logística
df_long <- df %>%
  tidyr::pivot_longer(cols = c(voto_amlo, voto_no_amlo), 
                      names_to = "voto", values_to = "conteo") %>%
  mutate(voto_bin = ifelse(voto == "voto_amlo", 1, 0))

# Modelo logístico
modelo_log <- glm(voto_bin ~ tono_de_piel, weights = conteo, data = df_long, family = binomial())

# Mostrar resumen del modelo
summary(modelo_log)


########################## Voto por AMLO por autopercepción mestiza 2019


unique(X2019$etid)

# Filtrar datos eliminando valores perdidos en etid (7 y NA)
X2019_etnico <- X2019_2[!(X2019_2$etid %in% c(7, NA)), ]

# Función para calcular el porcentaje de voto por AMLO en cada grupo étnico
calcular_porcentaje <- function(df, grupo) {
  total_grupo <- sum(df$etid == grupo, na.rm = TRUE)
  total_amlo <- sum(df$etid == grupo & df$vb3n == 101, na.rm = TRUE)
  porcentaje <- (total_amlo / total_grupo) * 100
  return(round(porcentaje, 2))
}

# Aplicamos la función a cada grupo étnico
porcentajes <- data.frame(
  Grupo_Etnico = c("Blanca", "Mestiza", "Indígena", "Negra", "Mulata"),
  Porcentaje_Voto_AMLO = c(
    calcular_porcentaje(X2019_filtrado, 1),
    calcular_porcentaje(X2019_filtrado, 2),
    calcular_porcentaje(X2019_filtrado, 3),
    calcular_porcentaje(X2019_filtrado, 4),
    calcular_porcentaje(X2019_filtrado, 5)
  )
)

# Mostrar los resultados
print(porcentajes)

###############
rm()

X2019 <- read_dta("2019.dta") 

library(margins)

# Calcular efectos marginales de colorr sobre la probabilidad de votar por AMLO
marg <- margins(modelo_logit)
summary(marg)
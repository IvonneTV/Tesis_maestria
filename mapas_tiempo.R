nueva_ruta <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Docs_Tesis/"
setwd(nueva_ruta)
getwd()

library(readxl)
library(dplyr)
library(openxlsx)
library(tidyr)
#Obtención 
# Leer los datos desde un archivo CSV
data <- read.xlsx("fuentes_id.xlsx", sheet="principal")

# Filtrar los datos para obtener solo las filas que tienen el nombre del cenote
filtered_data <- data %>%
  filter(!is.na(Cenote) & Cenote != "")

# Obtener el primer año en el que aparece cada cenote
# Aquí asumimos que los años están en la columna `Año_actualizacion`
first_year_data <- filtered_data %>%
  group_by(Cenote) %>%
  arrange(Año) %>%
  slice(1) %>%
  ungroup()

# Ver el resultado
print(first_year_data)

write.xlsx(first_year_data, "first_year_data.xlsx", rowNames = FALSE)



#OBTENER BASES DE DATOS CON EL ULTIMO AÑO REGISTRADO PARA CADA CENOTE


# Filtrar los datos para obtener solo las filas que tienen el nombre del cenote
filtered_data <- data %>%
  filter(!is.na(Cenote) & Cenote != "")

# Obtener el último año en el que aparece cada cenote
# Aquí asumimos que los años están en la columna `Año_actualizacion`
last_year_data <- filtered_data %>%
  group_by(Cenote) %>%
  arrange(desc(Año)) %>%
  slice(1) %>%
  ungroup()

# Ver el resultado
print(last_year_data)

write.xlsx(last_year_data, "last_year_data.xlsx", rowNames = FALSE)


# SACAR LA DIFERENCIA DE AÑOS DE CADA CENOTE ENTRE EL ULTIMO AÑO Y EL PRIMERO 

# Unir los data frames por la columna Cenote
merged_data <- merge(first_year_data, last_year_data, by = "Cenote", suffixes = c("_first", "_last"))

# Calcular la diferencia de años
merged_data <- merged_data %>%
  mutate(Diferencia_Anios = Año_last - Año_first)

# Ver el resultado
print(merged_data)

#ELIMINAR TODAS LAS FILAS DONDE LA DIFERENCIA DE AÑOS DE CADA CENOTE SEA IGUAL A 0 

# Eliminar los cenotes que tienen 0 en la diferencia de años
filtered_data <- merged_data %>%
  filter(Diferencia_Anios != 0)

# Ver el resultado
print(filtered_data)


write.xlsx(filtered_data, "cenote_diferencia_años.xlsx", rowNames = FALSE)


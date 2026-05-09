nueva_ruta <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Docs_Tesis/"
setwd(nueva_ruta)
getwd()

#Now is the union of catalogs 
library(readxl)
library(dplyr)
library(openxlsx)
library(tidyr)

#FORMACION DEL DOCUMENTO FUENTES_ID  ------No volver a hacer porque ya tiene modificaciones de cenotes-------

# Acceder a una hoja específica
dist_sp_fuentes <- "Original_ID_Corr_tiempo"  
dist_sp_fuentes <- read_excel("C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Docs_Tesis/Distribucion_de_especies.xlsx", sheet = "Original_ID_Corr_tiempo")
  
actual_y_no_actual<-read_excel("C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Docs_Tesis/actual_y_no_actual.xlsx", sheet = "actualizacion_sca")

# Realizar la unión basada en la columna ID
fuentes_id <- merge(actual_y_no_actual,dist_sp_fuentes [, c("ID", "Fuentes")], by = "ID", all.x = TRUE)

# Escribir la tabla en un archivo Excel
write.xlsx(fuentes_id, "fuentes_id.xlsx", rowNames = FALSE)


#----------------------------- CORRER ESTE DOCUMENTO DE FUENTES ID---------------------------------------------
fuentes_id<- read.xlsx("fuentes_id.xlsx")

# Cambiar el nombre de la columna
fuentes_id <- fuentes_id %>% 
  rename(Fuente = Fuentes)

#CATALOGOS 

catalog_biblio <- read_excel("Catalogos_tesis.xlsx", sheet = "Catalg_Biblio")

catalog_sp <- read_excel("Catalogos_tesis.xlsx", sheet = "Catalog_sp")

catalog_cenote <- read_excel("Catalogos_tesis.xlsx", sheet = "catalog_cen_unicos")

#------------------------------------------------------------------------------------------------------------

#CONEXION CENOTES EN BIBLIOGRAFIA
# Fusionar los datos del catálogo de biblio con los datos completos usando la columna "Fuente" como clave de fusión
datos_fusionados <- inner_join(fuentes_id, catalog_biblio, by = "Fuente")

# Agrupar los datos por fuente y recopilar todas los cenotes únicos para cada fuente
cenotes_por_fuente <- datos_fusionados %>%
  group_by(Fuente) %>%
  summarize(Cenote = paste(unique(Cenote), collapse = ", "))

# Mostrar las especies junto con las fuentes asociadas
print(cenotes_por_fuente)



# Separar los cenotes por comas en diferentes columnas
datos_separados <- separate(cenotes_por_fuente, Cenote, into = paste0("Cenote_", 1:50), sep = ", ", extra = "drop")



#PONER EL ID DEL CATALOGO DE CENOTES PARA CADA UNO DE LOS CENOTES EN CADA BIBLIOGRAFIA

conexion_ceno_biblio<- read_excel("conexion_ceno_biblio.xlsx")  

# Mapear los nombres de los cenotes a los IDs
conexion_ceno_biblio1 <- conexion_ceno_biblio %>%
  mutate(across(starts_with("Cenote"), ~ ifelse(. %in% catalog_cenote$Cenote, 
                                                 catalog_cenote$ID_Iv[match(., catalog_cenote$Cenote)], 
                                                                                                 .)))



# Muestra los datos actualizados
print(conexion_ceno_biblio1)

#CREAR UN DOCUMENTO EN EXCEL CON LAS DOS BASES DE DATOS 

# Crear un objeto de libro de Excel
wb <- createWorkbook()

# Agregar las hojas al libro
addWorksheet(wb, "name")
addWorksheet(wb, "id")

# Escribir los datos en las hojas
writeData(wb, "name", datos_separados)
writeData(wb, "id", conexion_ceno_biblio1)

# Guardar el libro de Excel
saveWorkbook(wb, "conexion_ceno_biblio.xlsx") 




#----------------------------------------------------------------------------------------------------------------


# CONEXION CENOTES EN ESPECIES 

# Fusionar los datos del catálogo de biblio con los datos completos usando la columna "Fuente" como clave de fusión
datos_fusionados <- inner_join(fuentes_id, catalog_sp, by = "Especie")

# Agrupar los datos por fuente y recopilar todas los cenotes únicos para cada fuente
cenote_por_sp <- datos_fusionados %>%
  group_by(Especie) %>%
  summarize(Cenote = paste(unique(Cenote), collapse = ", "))

# Mostrar las especies junto con las fuentes asociadas
print(cenote_por_sp)


# Separar los cenotes por comas en diferentes columnas
datos_separados <- separate(cenote_por_sp, Cenote, into = paste0("Cenote_", 1:195), sep = ", ", extra = "drop")


# Escribir la tabla en un archivo Excel----solo para ver en cuantas columnas separar----------
write.xlsx(datos_separados, "conexion_ceno_sp.xlsx", rowNames = FALSE)



#PONER EL ID DEL CATALOGO DE CENOTES PARA CADA UNO DE LOS CENOTES EN CADA ESPECIE 


# Mapear los nombres de los cenotes a los IDs
conexion_ceno_sp1 <- datos_separados %>%
  mutate(across(starts_with("Cenote"), ~ ifelse(. %in% catalog_cenote$Cenote, 
                                                catalog_cenote$ID_Iv[match(., catalog_cenote$Cenote)], 
                                                .)))
# Muestra los datos actualizados
print(conexion_ceno_sp1)


#CREAR UN DOCUMENTO EN EXCEL CON LAS DOS BASES DE DATOS 

# Muestra los datos actualizados
print(conexion_ceno_sp1)

# Crear un objeto de libro de Excel
wb <- createWorkbook()

# Agregar las hojas al libro
addWorksheet(wb, "name")
addWorksheet(wb, "id")

# Escribir los datos en las hojas
writeData(wb, "name", datos_separados)
writeData(wb, "id", conexion_ceno_sp1)

# Guardar el libro de Excel
saveWorkbook(wb, "conexion_ceno_sp.xlsx")


#-----------------------------------------------------------------------------------------------------------------

# CONEXION ESPECIES EN CENOTES 


# Fusionar los datos del catálogo de biblio con los datos completos usando la columna "Fuente" como clave de fusión
datos_fusionados <- inner_join(fuentes_id, catalog_cenote, by = "Cenote")

# Agrupar los datos por fuente y recopilar todas los cenotes únicos para cada fuente
sp_por_cenote <- datos_fusionados %>%
  group_by(Cenote) %>%
  summarize(Especie = paste(unique(Especie), collapse = ", "))

# Mostrar las especies junto con las fuentes asociadas
print(sp_por_cenote)


# Separar los cenotes por comas en diferentes columnas
datos_separados <- separate(sp_por_cenote, Especie, into = paste0("Especie_", 1:22), sep = ", ", extra = "drop")


# Escribir la tabla en un archivo Excel
write.xlsx(datos_separados, "conexion_sp_ceno.xlsx", rowNames = FALSE)



#PONER EL ID DEL CATALOGO DE CENOTES PARA CADA UNO DE LOS CENOTES EN CADA ESPECIE 

# Mapear los nombres de los cenotes a los IDs
conexion_sp_ceno1 <- datos_separados %>%
  mutate(across(starts_with("Especie"), ~ ifelse(. %in% catalog_sp$Especie, 
                                                catalog_sp$AphiaID[match(., catalog_sp$Especie)], 
                                                .)))
# Muestra los datos actualizados
print(conexion_sp_ceno1)


#CREAR UN DOCUMENTO EN EXCEL CON LAS DOS BASES DE DATOS 

# Crear un objeto de libro de Excel
wb <- createWorkbook()

# Agregar las hojas al libro
addWorksheet(wb, "name")
addWorksheet(wb, "id")

# Escribir los datos en las hojas
writeData(wb, "name", datos_separados)
writeData(wb, "id", conexion_sp_ceno1)

# Guardar el libro de Excel
saveWorkbook(wb, "conexion_sp_ceno.xlsx")


#----------------------------------------------------------------------------------------------------------------


#CONEXION ESPECIES EN BIBLIO 

# Fusionar los datos para relacionar la información de sp con su bibliografía
datos_fusionados <- left_join(fuentes_id, catalog_biblio, by = "Fuente")

# Agrupar los datos por especie y recopilar todas las fuentes únicas para cada especie
especie_por_fuente <- datos_fusionados %>%
  group_by(Fuente) %>%
  summarize(Especie = paste(unique(Especie), collapse = ", "))

# Mostrar las especies junto con las fuentes asociadas
print(especie_por_fuente)

# Eliminar la última fila del documento "especies_po_fuente"---Solo utilizarlo 1 vez-------
especie_por_fuente <- head(especie_por_fuente, -1)

# Separar los cenotes por comas en diferentes columnas
datos_separados <- separate(especie_por_fuente, Especie, into = paste0("Especie_", 1:57), sep = ", ", extra = "drop")

# Escribir la tabla en un archivo Excel
write.xlsx(datos_separados, "conexion_sp_biblio.xlsx", rowNames = FALSE)


#PONER EL ID DEL CATALOGO DE CENOTES PARA CADA UNO DE LOS CENOTES EN CADA BIBLIOGRAFIA


# Mapear los nombres de los cenotes a los IDs
conexion_sp_biblio1 <- datos_separados %>%
  mutate(across(starts_with("Especie"), ~ ifelse(. %in% catalog_sp$Especie, 
                                                catalog_sp$AphiaID[match(., catalog_sp$Especie)], 
                                                .)))
# Muestra los datos actualizados
print(conexion_sp_biblio1)



#CREAR UN DOCUMENTO EN EXCEL CON LAS DOS BASES DE DATOS 

# Crear un objeto de libro de Excel
wb <- createWorkbook()

# Agregar las hojas al libro
addWorksheet(wb, "name")
addWorksheet(wb, "id")

# Escribir los datos en las hojas
writeData(wb, "name", datos_separados)
writeData(wb, "id", conexion_sp_biblio1)

# Guardar el libro de Excel
saveWorkbook(wb, "conexion_sp_biblio.xlsx")


#-----------------------------------------------------------------------------------------------------------------


#CONEXION BIBLIO EN ESPECIES

# Fusionar los datos del catálogo de especies con los datos completos usando la columna "Especie" como clave de fusión
datos_fusionados <- inner_join(fuentes_id, catalog_sp, by = "Especie")

# Agrupar los datos por especie y recopilar todas las fuentes únicas para cada especie
fuentes_por_especie <- datos_fusionados %>%
  group_by(Especie) %>%
  summarize(Fuente = paste(unique(Fuente), collapse = "/ "))

# Mostrar las especies junto con las fuentes asociadas
print(fuentes_por_especie)

# Separar los cenotes por comas en diferentes columnas
datos_separados <- separate(fuentes_por_especie, Fuente, into = paste0("Fuente_", 1:37), sep = "/ ", extra = "drop")

# Escribir la tabla en un archivo Excel
write.xlsx(datos_separados, "conexion_biblio_sp.xlsx", rowNames = FALSE)


#PONER EL ID DEL CATALOGO DE CENOTES PARA CADA UNO DE LOS CENOTES EN CADA BIBLIOGRAFIA


# Mapear los nombres de los cenotes a los IDs
conexion_biblio_sp1 <- datos_separados %>%
  mutate(across(starts_with("Fuente"), ~ ifelse(. %in% catalog_biblio$Fuente, 
                                                catalog_biblio$ID[match(., catalog_biblio$Fuente)], 
                                                .)))
# Muestra los datos actualizados
print(conexion_biblio_sp1)



#CREAR UN DOCUMENTO EN EXCEL CON LAS DOS BASES DE DATOS 

# Crear un objeto de libro de Excel
wb <- createWorkbook()

# Agregar las hojas al libro
addWorksheet(wb, "name")
addWorksheet(wb, "id")

# Escribir los datos en las hojas
writeData(wb, "name", datos_separados)
writeData(wb, "id", conexion_biblio_sp1)

# Guardar el libro de Excel
saveWorkbook(wb, "conexion_biblio_sp.xlsx")



#-----------------------------------------------------------------------------------------------------------------

#CAMBIAR LOS NOMBRES DE LOS CENOTES SCA PARA DARLES UNA ID UNICA


catalog_cenote <- read_excel("C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Docs_Tesis/Catalogos_tesis.xlsx", sheet = "ceno_sca")

catalog_cenote1 <- read_excel("C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Docs_Tesis/Catalogos_tesis.xlsx", sheet = "Catalog_cenotes_borrado")

# Fusionar los dataframes basados en las coordenadas compartidas
datos_actualizados <- merge(actual_y_no_actual, catalog_cenote, by = c("Longitud", "Latitud"), all.x = TRUE)

# Mostrar el resultado
print(datos_actualizados)

write.xlsx(datos_actualizados1, "datos_actualizados1.xlsx", rowNames = FALSE)



#-----------UNION DE LOS DOCUMENTOS NUM. DE REGISTROS Y NUM. DE SP EN LOS 175 CENOTES---------

cenote_diferencia_años <- read_excel("cenote_diferencia_años.xlsx", sheet = "Sheet 2")

sp_cen_comp_map<-read.csv("sp_cen_comp_map.csv")

# Realizar el join basado en la columna Cenote
merged_data <- cenote_diferencia_años %>%
  left_join(sp_cen_comp_map %>% select(Cenote, Registros.observaciones, SUMA), by = "Cenote")

# Filtrar las filas que tienen NA en las columnas de sp_cen_comp_map
filtered_data <- merged_data %>%
  filter(!is.na(Registros.observaciones) & !is.na(SUMA))

# Ver el resultado
print(filtered_data)

#Agregar el ID DEL CENOTE 

# Realizar el join para agregar la columna ID_Iv
final_data <- filtered_data %>%
  left_join(sp_cen_comp_map %>% select(Cenote, ID_Iv), by = "Cenote")

print(final_data)


write.xlsx(final_data, "sp_cen_comp_map2.xlsx", rowNames = FALSE)

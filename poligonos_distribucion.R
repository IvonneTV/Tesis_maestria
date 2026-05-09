nueva_ruta <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Docs_Tesis/"
setwd(nueva_ruta)
getwd()

library(readxl)
library(ggplot2)
library(leaflet)
library(sp)
library(rgdal)
library(sf)
library(dplyr)
library(sf)

###############Typhlyas pearsei################

# Obtener información sobre el archivo Shapefile
info_shapefile <- ogrInfo("C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/Portal_de_geoinformacion/Mapa_estatal/dest2019gw.shp")

# Imprimir la informacion para conocer el nombre de la capa
print(info_shapefile)

# Leer el archivo Shapefile
mapa_PY <- readOGR(dsn = "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/Portal_de_geoinformacion/Mapa_estatal/dest2019gw.shp",layer = "dest2019gw")

# Filtrar los datos para quedarte solo con los tres estados de interés
estados_interes <- c("Yucatan", "Quintana Roo", "Campeche")
mapa_PY <- mapa_PY[mapa_PY$NOM_ENT %in% estados_interes, ]

# Convertir mapa_PY a un objeto sf
mapa_sf <- st_as_sf(mapa_PY)

# Verificar la estructura del objeto sf
print(mapa_sf)

# Crear un mapa con ggplot2 utilizando el objeto sf
ggplot(data = mapa_sf) +
  geom_sf(fill = "lightgreen", color = "black") +
  labs(title = "Mapa de la Península de Yucatán",
       x = "Longitud",
       y = "Latitud") +
  theme_minimal()

#DATOS DE TYPHLIASINA

install.packages("htmltools")
library(htmltools)
library(sp)
library(leaflet)
library(readxl)
library(ggplot2)
library(ggspatial)
library(rgdal)

# Leer el archivo Excel
fuentes_id <- read_excel("C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Docs_Tesis/fuentes_id.xlsx")

# Crear el mapa de dispersión
fuentes_id_sp <- subset(fuentes_id, Especie == "Typhliasina pearsei")

# Eliminar filas con valores nulos en Latitud y Longitud
fuentes_id_typhliasina <- fuentes_id_sp[complete.cases(fuentes_id_sp$Latitud, fuentes_id_sp$Longitud), ]

print(fuentes_id_typhliasina)

# Convertir los datos de los puntos mapeados a un dataframe
puntos_df <- data.frame(Longitud = fuentes_id_typhliasina$Longitud, Latitud = fuentes_id_typhliasina$Latitud)

#AGREGAR POLIGONO DE DISTRIBUCION DE TYPHLIASINA

# Convertir puntos_df a un objeto sf (asegúrate de que tenga columnas Longitud y Latitud)
puntos_sf <- st_as_sf(puntos_df, coords = c("Longitud", "Latitud"), crs = 4326)  # Asume CRS WGS84
# Calcular el Convex Hull (polígono mínimo que encierra todos los puntos)
poligono_sf <- puntos_sf %>% 
  st_union() %>%          # Unir todos los puntos en una geometría
  st_convex_hull()        # Calcular el Convex Hull

ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "lightgreen", color = "black") +
  # Agregar los puntos de distribución
  geom_sf(data = puntos_sf, color = "blue", size = 2) +
  # Agregar el polígono de distribución
  geom_sf(data = poligono_sf, fill = "yellow", color = "blue", alpha = 0.3) +
  # Añadir etiquetas y título
  labs(x = "Longitud", y = "Latitud", title = "Polígono de Distribución de Typhliasina pearsei") +
  theme_minimal()

# Especifica el nombre y la ubicación del archivo de salida
mapa_typhliasina <- "mapa_typhliasina.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo



#AGREGAR CAPA DE DISTRIBUCIÓN DE LA IUCN DE TYPHLIASINA PEARSEI
# Cargar el shapefile de distribución de la IUCN
ruta_iucn <-  "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/IUCN/Typhlias_pearsei/data_0.shp"
iucn_sf <- st_read(ruta_iucn)



# Crear el mapa con la nueva capa
mapa <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
  # Agregar los puntos de distribución de Typhliasina
  geom_sf(data = puntos_sf, color = "red3", size = 1) +
  # Agregar el polígono de distribución de Typhliasina
  geom_sf(data = poligono_sf, fill = "blue", color = "blue2", alpha = 0.1) +
  # Agregar la capa de distribución de la IUCN
  geom_sf(data = iucn_sf, fill = "violet", color = "violetred", alpha = 0.2) +
  # Añadir etiquetas y título
  labs(x = "Longitud", y = "Latitud", title = "Distribución de Typhliasina pearsei e IUCN") +
  theme_minimal()

mapa

#AGREGAR LA CAPA DE ANP's a este mapa 

# Cargar el shapefile de ANP's
ruta_anp <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/ANP/232_ANP_ITRF08_21102024.shp"

# Cargar el shapefile de ANPs
anp_sf <- st_read(ruta_anp)


# Filtrar las ANPs que están en la Península de Yucatán

estados_yucatan <- c("Yucatán", "Quintana Roo", "Campeche")  # Ajusta según los nombres en tu shapefile
anp_yucatan_sf <- anp_sf %>% filter(ESTADOS %in% estados_yucatan)

names(anp_yucatan_sf)
head(anp_yucatan_sf)
str(anp_yucatan_sf)
# Crear el mapa con la nueva capa
mapa <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
  # Agregar los puntos de distribución de Typhliasina
  geom_sf(data = puntos_sf, color = "red3", size = 0.5) +
    # Agregar el polígono de distribución de Typhliasina
  geom_sf(data = poligono_sf, fill = "darkblue", color = "blue", alpha = 0.3) +
  # Agregar la capa de distribución de la IUCN
  geom_sf(data = iucn_sf, fill = "darkviolet", color = "violet", alpha = 0.2) +
  # Agregar la capa de ANPs de la Península de Yucatán
  geom_sf(data = anp_yucatan_sf, fill = "green", color = "darkgreen", alpha = 0.4) +
  # Añadir etiquetas y título
  labs(
    title = "Typhliasina pearsei",
    fill = "Leyenda (Polígonos)",  # Título de la leyenda de `fill`
    color = "Leyenda (Puntos)") +  # Título de la leyenda de `color`
  # Personalizar los colores de las leyendas
  scale_fill_manual(
    values = c(
      "Estados" = "lightgreen",
      "Distribución Typhliasina" = "yellow",
      "Áreas Naturales Protegidas" = "brown"
    )
  ) +
  scale_color_manual(
    values = c(
      "Puntos de distribución" = "blue")
  ) +
  theme_minimal()+
  annotation_scale(location = "br",pad_x = unit(0.5,"in"),pad_y =unit(0.5,"in"), width_hint= 0.25 )+ #Escala 
  annotation_north_arrow(location = "tl", which_north = "true", pad_x = unit(1,"in"),pad_y =unit(1,"in"),style=north_arrow_fancy_orienteering)+ #rosa de los vientos 
  theme(
    panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1                       # Grosor del marco
        ))
  
mapa

# Especifica el nombre y la ubicación del archivo de salida
mapa_anp <- "mapa_typhliasina_anp.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo

# Guardar el mapa
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa, width = 15, height = 8, dpi = 300)


##########Calcular las áreas de intersección###########

library(conflicted)

# Definir un CRS proyectado común (EPSG:6372)
crs_proyectado <- 6372

# Transformar las capas
poligono_sf <- st_transform(poligono_sf, crs_proyectado)
iucn_sf <- st_transform(iucn_sf, crs_proyectado)
anp_sf <- st_transform(anp_yucatan_sf, crs_proyectado)


# Intersección de los polígonos de datos y la IUCN
interseccion_datos_iucn <- st_intersection(poligono_sf, iucn_sf)

# Intersección de los tres polígonos
interseccion_tres <- st_intersection(interseccion_datos_iucn, anp_sf)

# Calcular área en unidades del CRS (metros cuadrados para EPSG:6372)
interseccion_datos_iucn$area_m2 <- st_area(interseccion_datos_iucn)
interseccion_tres$area_m2 <- st_area(interseccion_tres)

# Convertir el área a kilómetros cuadrados si es necesario
interseccion_datos_iucn$area_km2 <- as.numeric(interseccion_datos_iucn$area_m2) / 1e6
interseccion_tres$area_km2 <- as.numeric(interseccion_tres$area_m2) / 1e6

View(interseccion_datos_iucn)
View(interseccion_tres)

interseccion_datos_iucn$area_km2
interseccion_tres$area_km2

summary(interseccion_datos_iucn$area_km2)
summary(interseccion_tres$area_km2)


######    TYOHLYAS PEARSEI
mapa1.1 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4")+
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )
mapa1.1

# Guardar el mapa
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa1.1, width = 15, height = 8, dpi = 300)

mapa1.2 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
  # Agregar los puntos de distribución de Creaseria
  geom_sf(data = puntos_sf, color = "red3", size = 0.5) +
  # Agregar el polígono de distribución de Creaseria
  geom_sf(data = poligono_sf, fill = "darkblue", color = "blue", alpha = 0.3) +
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )

mapa1.2

mapa_anp <- "mapa_creaseria_1.2.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa1.2, width = 15, height = 8, dpi = 300)


mapa1.3 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
  # Agregar la capa de distribución de la IUCN
  geom_sf(data = iucn_sf, fill = "darkviolet", color = "violet", alpha = 0.2) +
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )

mapa1.3

mapa_anp <- "mapa_creaseria_1.3.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa1.3, width = 15, height = 8, dpi = 300)


mapa1.4 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
  # Agregar la capa de ANPs de la Península de Yucatán
  geom_sf(data = anp_yucatan_sf, fill = "green", color = "darkgreen", alpha = 0.4) +
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )

mapa1.4

mapa_anp <- "mapa_creaseria_1.4.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa1.4, width = 15, height = 8, dpi = 300)

######Creaseria morleyi######

# Obtener información sobre el archivo Shapefile
info_shapefile <- ogrInfo("C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/Portal_de_geoinformacion/Mapa_estatal/dest2019gw.shp")

# Imprimir la información para conocer el nombre de la capa
print(info_shapefile)

# Leer el archivo Shapefile
mapa_PY <- readOGR(dsn = "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/Portal_de_geoinformacion/Mapa_estatal/dest2019gw.shp",layer = "dest2019gw")


# Filtrar los datos para quedarte solo con los tres estados de interés
estados_interes <- c("Yucatan", "Quintana Roo", "Campeche")
mapa_PY <- mapa_PY[mapa_PY$NOM_ENT %in% estados_interes, ]

# Convertir mapa_PY a un objeto sf
mapa_sf <- st_as_sf(mapa_PY)

# Verificar la estructura del objeto sf
print(mapa_sf)

# Crear un mapa con ggplot2 utilizando el objeto sf
ggplot(data = mapa_sf) +
  geom_sf(fill = "lightgreen", color = "black") +
  labs(title = "Mapa de la Península de Yucatán",
       x = "Longitud",
       y = "Latitud") +
  theme_minimal()

# Leer el archivo Excel
fuentes_id <- read_excel("fuentes_id.xlsx")

# Crear el mapa de dispersión
fuentes_id_sp <- subset(fuentes_id, Especie == "Creaseria morleyi")

# Eliminar filas con valores nulos en Latitud y Longitud
fuentes_id_creaseria <- fuentes_id_sp[complete.cases(fuentes_id_sp$Latitud, fuentes_id_sp$Longitud), ]

print(fuentes_id_creaseria)

# Convertir los datos de los puntos mapeados a un dataframe
puntos_df <- data.frame(Longitud = fuentes_id_creaseria$Longitud, Latitud = fuentes_id_creaseria$Latitud)

#AGREGAR POLIGONO DE DISTRIBUCION DE CREASERIA MORLEYI

# Convertir puntos_df a un objeto sf (asegúrate de que tenga columnas Longitud y Latitud)
puntos_sf <- st_as_sf(puntos_df, coords = c("Longitud", "Latitud"), crs = 4326)  # Asume CRS WGS84
# Calcular el Convex Hull (polígono mínimo que encierra todos los puntos)
poligono_sf <- puntos_sf %>% 
  st_union() %>%          # Unir todos los puntos en una geometría
  st_convex_hull()        # Calcular el Convex Hull

ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "lightgreen", color = "black") +
  # Agregar los puntos de distribución
  geom_sf(data = puntos_sf, color = "blue", size = 2) +
  # Agregar el polígono de distribución
  geom_sf(data = poligono_sf, fill = "yellow", color = "blue", alpha = 0.3) +
  # Añadir etiquetas y título
  labs(x = "Longitud", y = "Latitud", title = "Polígono de Distribución de Creaseria morleyi") +
  theme_minimal()



#AGREGAR CAPA DE DISTRIBUCIÓN DE LA IUCN DE CREASERIA MORLEYI
# Cargar el shapefile de distribución de la IUCN
ruta_iucn <-  "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/IUCN/Creaseria_morleyi/data_0.shp"
iucn_sf <- st_read(ruta_iucn)


#AGREGAR LA CAPA DE ANP's a este mapa 

# Cargar el shapefile de ANP's
ruta_anp <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/ANP/232_ANP_ITRF08_21102024.shp"

# Cargar el shapefile de ANPs
anp_sf <- st_read(ruta_anp)


# Filtrar las ANPs que están en la Península de Yucatán
estados_yucatan <- c("Yucatán", "Quintana Roo", "Campeche")  # Ajusta según los nombres en tu shapefile
anp_yucatan_sf <- anp_sf %>% filter(ESTADOS %in% estados_yucatan)

names(anp_yucatan_sf)
head(anp_yucatan_sf)
str(anp_yucatan_sf)
# Crear el mapa con la nueva capa
mapa1 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
  # Agregar los puntos de distribución de Creaseria
  geom_sf(data = puntos_sf, color = "red3", size = 0.5) +
  # Agregar el polígono de distribución de Creaseria
  geom_sf(data = poligono_sf, fill = "darkblue", color = "blue", alpha = 0.3) +
  # Agregar la capa de distribución de la IUCN
  geom_sf(data = iucn_sf, fill = "darkviolet", color = "violet", alpha = 0.2) +
  # Agregar la capa de ANPs de la Península de Yucatán
  geom_sf(data = anp_yucatan_sf, fill = "green", color = "darkgreen", alpha = 0.4) +
  # Añadir etiquetas y título
  labs(
    title = "Creaseria morleyi"
  ) +
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )

mapa1



# Especifica el nombre y la ubicación del archivo de salida
mapa_anp <- "mapa_creaseria_anp.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo

# Guardar el mapa
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa1, width = 15, height = 8, dpi = 300)


######
mapa2.1 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4")+
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )
mapa2.1

# Guardar el mapa
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa2.1, width = 15, height = 8, dpi = 300)

mapa2.2 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
  # Agregar los puntos de distribución de Creaseria
  geom_sf(data = puntos_sf, color = "red3", size = 0.5) +
  # Agregar el polígono de distribución de Creaseria
  geom_sf(data = poligono_sf, fill = "darkblue", color = "blue", alpha = 0.3) +
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )

mapa2.2

mapa_anp <- "mapa_creaseria_2.2.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa2.2, width = 15, height = 8, dpi = 300)


mapa2.3 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
  # Agregar la capa de distribución de la IUCN
  geom_sf(data = iucn_sf, fill = "darkviolet", color = "violet", alpha = 0.2) +
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )

mapa2.3

mapa_anp <- "mapa_creaseria_2.3.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa2.3, width = 15, height = 8, dpi = 300)


mapa2.4 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
    # Agregar la capa de ANPs de la Península de Yucatán
  geom_sf(data = anp_yucatan_sf, fill = "green", color = "darkgreen", alpha = 0.4) +
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )

mapa2.4

mapa_anp <- "mapa_creaseria_2.4.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa2.4, width = 15, height = 8, dpi = 300)



######Ophisternon infernale############



#DATOS DE Ophisternon


# Leer el archivo Excel
fuentes_id <- read_excel("fuentes_id.xlsx")

# Crear el mapa de dispersión
fuentes_id_sp <- subset(fuentes_id, Especie == "Ophisternon infernale")

# Eliminar filas con valores nulos en Latitud y Longitud
fuentes_id_ophisternon <- fuentes_id_sp[complete.cases(fuentes_id_sp$Latitud, fuentes_id_sp$Longitud), ]

print(fuentes_id_ophisternon)

# Convertir los datos de los puntos mapeados a un dataframe
puntos_df <- data.frame(Longitud = fuentes_id_ophisternon$Longitud, Latitud = fuentes_id_ophisternon$Latitud)

#AGREGAR POLIGONO DE DISTRIBUCION DE OPHISTERNON INFERNALE

# Convertir puntos_df a un objeto sf (asegúrate de que tenga columnas Longitud y Latitud)
puntos_sf <- st_as_sf(puntos_df, coords = c("Longitud", "Latitud"), crs = 4326)  # Asume CRS WGS84
# Calcular el Convex Hull (polígono mínimo que encierra todos los puntos)
poligono_sf <- puntos_sf %>% 
  st_union() %>%          # Unir todos los puntos en una geometría
  st_convex_hull()        # Calcular el Convex Hull

ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "lightgreen", color = "black") +
  # Agregar los puntos de distribución
  geom_sf(data = puntos_sf, color = "blue", size = 2) +
  # Agregar el polígono de distribución
  geom_sf(data = poligono_sf, fill = "yellow", color = "blue", alpha = 0.3) +
  # Añadir etiquetas y título
  labs(x = "Longitud", y = "Latitud", title = "Polígono de Distribución de Ophisternon infernale") +
  theme_minimal()



#AGREGAR CAPA DE DISTRIBUCIÓN DE LA IUCN DE CREASERIA MORLEYI
# Cargar el shapefile de distribución de la IUCN
ruta_iucn <-  "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/IUCN/Ophisternon_infernale/data_0.shp"
iucn_sf <- st_read(ruta_iucn)


#AGREGAR LA CAPA DE ANP's a este mapa 

# Cargar el shapefile de ANP's
ruta_anp <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/ANP/232_ANP_ITRF08_21102024.shp"

# Cargar el shapefile de ANPs
anp_sf <- st_read(ruta_anp)


# Filtrar las ANPs que están en la Península de Yucatán
estados_yucatan <- c("Yucatán", "Quintana Roo", "Campeche")  # Ajusta según los nombres en tu shapefile
anp_yucatan_sf <- anp_sf %>% filter(ESTADOS %in% estados_yucatan)

# Crear el mapa con la nueva capa
mapa2 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
  # Agregar los puntos de distribución de Creaseria
  geom_sf(data = puntos_sf, color = "red3", size = 0.5) +
  # Agregar el polígono de distribución de Creaseria
  geom_sf(data = poligono_sf, fill = "darkblue", color = "blue", alpha = 0.3) +
  # Agregar la capa de distribución de la IUCN
  geom_sf(data = iucn_sf, fill = "darkviolet", color = "violet", alpha = 0.2) +
  # Agregar la capa de ANPs de la Península de Yucatán
  geom_sf(data = anp_yucatan_sf, fill = "green", color = "darkgreen", alpha = 0.4) +
  # Añadir etiquetas y título
  labs(
    title = "Ophisternon infernale"
  ) +
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )

mapa2

# Especifica el nombre y la ubicación del archivo de salida
mapa_anp <- "mapa_ophisternon_anp.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo

# Guardar el mapa
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa2, width = 15, height = 8, dpi = 300)




######Typhlatya campecheae########

# Leer el archivo Excel
fuentes_id <- read_excel("fuentes_id.xlsx")

# Crear el mapa de dispersión
fuentes_id_sp <- subset(fuentes_id, Especie == "Typhlatya campecheae")

# Eliminar filas con valores nulos en Latitud y Longitud
fuentes_id_typhlatya_campecheae <- fuentes_id_sp[complete.cases(fuentes_id_sp$Latitud, fuentes_id_sp$Longitud), ]

print(fuentes_id_typhlatya_campecheae)

# Convertir los datos de los puntos mapeados a un dataframe
puntos_df <- data.frame(Longitud = fuentes_id_typhlatya_campecheae$Longitud, Latitud = fuentes_id_typhlatya_campecheae$Latitud)

#AGREGAR POLIGONO DE DISTRIBUCION DE TYPHLATYA CAMPECHEAE

# Convertir puntos_df a un objeto sf (asegúrate de que tenga columnas Longitud y Latitud)
puntos_sf <- st_as_sf(puntos_df, coords = c("Longitud", "Latitud"), crs = 4326)  # Asume CRS WGS84
# Calcular el Convex Hull (polígono mínimo que encierra todos los puntos)
poligono_sf <- puntos_sf %>% 
  st_union() %>%          # Unir todos los puntos en una geometría
  st_convex_hull()        # Calcular el Convex Hull

#AGREGAR CAPA DE DISTRIBUCIÓN DE LA IUCN DE TYPHLATYA CAMPECHEAE
# Cargar el shapefile de distribución de la IUCN
ruta_iucn <-  "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/IUCN/Typhlatya_campecheae/data_0.shp"
iucn_sf <- st_read(ruta_iucn)

#AGREGAR LA CAPA DE ANP's a este mapa 

# Cargar el shapefile de ANP's
ruta_anp <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/ANP/232_ANP_ITRF08_21102024.shp"

# Cargar el shapefile de ANPs
anp_sf <- st_read(ruta_anp)


# Filtrar las ANPs que están en la Península de Yucatán
estados_yucatan <- c("Yucatán", "Quintana Roo", "Campeche")  # Ajusta según los nombres en tu shapefile
anp_yucatan_sf <- anp_sf %>% filter(ESTADOS %in% estados_yucatan)

# Crear el mapa con la nueva capa
# Crear el mapa de dispersión
fuentes_id_sp <- subset(fuentes_id, Especie == "Ophisternon infernale")

# Eliminar filas con valores nulos en Latitud y Longitud
fuentes_id_ophisternon <- fuentes_id_sp[complete.cases(fuentes_id_sp$Latitud, fuentes_id_sp$Longitud), ]

print(fuentes_id_ophisternon)

# Convertir los datos de los puntos mapeados a un dataframe
puntos_df <- data.frame(Longitud = fuentes_id_ophisternon$Longitud, Latitud = fuentes_id_ophisternon$Latitud)

#AGREGAR POLIGONO DE DISTRIBUCION DE TYPHLATYA CAMPECHEAE

# Convertir puntos_df a un objeto sf (asegúrate de que tenga columnas Longitud y Latitud)
puntos_sf <- st_as_sf(puntos_df, coords = c("Longitud", "Latitud"), crs = 4326)  # Asume CRS WGS84
# Calcular el Convex Hull (polígono mínimo que encierra todos los puntos)
poligono_sf <- puntos_sf %>% 
  st_union() %>%          # Unir todos los puntos en una geometría
  st_convex_hull()        # Calcular el Convex Hull

ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "lightgreen", color = "black") +
  # Agregar los puntos de distribución
  geom_sf(data = puntos_sf, color = "blue", size = 2) +
  # Agregar el polígono de distribución
  geom_sf(data = poligono_sf, fill = "yellow", color = "blue", alpha = 0.3) +
  # Añadir etiquetas y título
  labs(x = "Longitud", y = "Latitud", title = "Polígono de Distribución de Typhlatya campecheae") +
  theme_minimal()



#AGREGAR CAPA DE DISTRIBUCIÓN DE LA IUCN DE CREASERIA MORLEYI
# Cargar el shapefile de distribución de la IUCN
ruta_iucn <-  "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/IUCN/Ophisternon_infernale/data_0.shp"
iucn_sf <- st_read(ruta_iucn)


#AGREGAR LA CAPA DE ANP's a este mapa 

# Cargar el shapefile de ANP's
ruta_anp <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/ANP/232_ANP_ITRF08_21102024.shp"

# Cargar el shapefile de ANPs
anp_sf <- st_read(ruta_anp)


# Filtrar las ANPs que están en la Península de Yucatán
estados_yucatan <- c("Yucatán", "Quintana Roo", "Campeche")  # Ajusta según los nombres en tu shapefile
anp_yucatan_sf <- anp_sf %>% filter(ESTADOS %in% estados_yucatan)

# Crear el mapa con la nueva capa
mapa3 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
  # Agregar los puntos de distribución de Creaseria
  geom_sf(data = puntos_sf, color = "red3", size = 0.5) +
  # Agregar el polígono de distribución de Creaseria
  geom_sf(data = poligono_sf, fill = "darkblue", color = "blue", alpha = 0.3) +
  # Agregar la capa de distribución de la IUCN
  geom_sf(data = iucn_sf, fill = "darkviolet", color = "violet", alpha = 0.2) +
  # Agregar la capa de ANPs de la Península de Yucatán
  geom_sf(data = anp_yucatan_sf, fill = "green", color = "darkgreen", alpha = 0.4) +
  # Añadir etiquetas y título
  labs(
    title = "Typhlatya campecheae"
  ) +
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )

mapa3

# Especifica el nombre y la ubicación del archivo de salida
mapa_anp <- "mapa_typhlatya_campecheae_anp.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo

# Guardar el mapa
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa3, width = 15, height = 8, dpi = 300)
 

#########Typhlatya mitchelli#######

 
# Leer el archivo Excel
fuentes_id <- read_excel("fuentes_id.xlsx")

# Crear el mapa de dispersión
fuentes_id_sp <- subset(fuentes_id, Especie == "Typhlatya mitchelli")

# Eliminar filas con valores nulos en Latitud y Longitud
fuentes_id_typhlatya_mitchelli <- fuentes_id_sp[complete.cases(fuentes_id_sp$Latitud, fuentes_id_sp$Longitud), ]

print(fuentes_id_typhlatya_mitchelli)

# Convertir los datos de los puntos mapeados a un dataframe
puntos_df <- data.frame(Longitud = fuentes_id_typhlatya_mitchelli$Longitud, Latitud = fuentes_id_typhlatya_mitchelli$Latitud)

#AGREGAR POLIGONO DE DISTRIBUCION DE TYPHLATYA MITCHELLI

# Convertir puntos_df a un objeto sf (asegúrate de que tenga columnas Longitud y Latitud)

puntos_sf <- st_as_sf(puntos_df, coords = c("Longitud", "Latitud"), crs = 4326)  # Asume CRS WGS84
# Calcular el Convex Hull (polígono mínimo que encierra todos los puntos)
poligono_sf <- puntos_sf %>% 
  st_union() %>%          # Unir todos los puntos en una geometría
  st_convex_hull()        # Calcular el Convex Hull

#AGREGAR CAPA DE DISTRIBUCIÓN DE LA IUCN DE TYPHLATYA CAMPECHEAE
# Cargar el shapefile de distribución de la IUCN
ruta_iucn <-  "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/IUCN/Typhlatya_mitchelli/data_0.shp"
iucn_sf <- st_read(ruta_iucn)

#AGREGAR LA CAPA DE ANP's a este mapa 

# Cargar el shapefile de ANP's
ruta_anp <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/ANP/232_ANP_ITRF08_21102024.shp"

# Cargar el shapefile de ANPs
anp_sf <- st_read(ruta_anp)


# Filtrar las ANPs que están en la Península de Yucatán
estados_yucatan <- c("Yucatán", "Quintana Roo", "Campeche")  # Ajusta según los nombres en tu shapefile
anp_yucatan_sf <- anp_sf %>% filter(ESTADOS %in% estados_yucatan)

# Crear el mapa de dispersión
fuentes_id_sp <- subset(fuentes_id, Especie == "Ophisternon mitchelli")

# Eliminar filas con valores nulos en Latitud y Longitud
fuentes_id_ophisternon <- fuentes_id_sp[complete.cases(fuentes_id_sp$Latitud, fuentes_id_sp$Longitud), ]

print(fuentes_id_typhlatya_mitchelli)

# Convertir los datos de los puntos mapeados a un dataframe
puntos_df <- data.frame(Longitud = fuentes_id_typhlatya_mitchelli$Longitud, Latitud = fuentes_id_typhlatya_mitchelli$Latitud)

#AGREGAR POLIGONO DE DISTRIBUCION DE TYPHLATYA MITCHELLI

# Convertir puntos_df a un objeto sf (asegúrate de que tenga columnas Longitud y Latitud)
puntos_sf <- st_as_sf(puntos_df, coords = c("Longitud", "Latitud"), crs = 4326)  # Asume CRS WGS84
# Calcular el Convex Hull (polígono mínimo que encierra todos los puntos)
poligono_sf <- puntos_sf %>% 
  st_union() %>%          # Unir todos los puntos en una geometría
  st_convex_hull()        # Calcular el Convex Hull


#AGREGAR CAPA DE DISTRIBUCIÓN DE LA IUCN DE CREASERIA MORLEYI
# Cargar el shapefile de distribución de la IUCN
ruta_iucn <-  "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/IUCN/Typhlatya_mitchelli/data_0.shp"
iucn_sf <- st_read(ruta_iucn)


#AGREGAR LA CAPA DE ANP's a este mapa 

# Cargar el shapefile de ANP's
ruta_anp <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/ANP/232_ANP_ITRF08_21102024.shp"

# Cargar el shapefile de ANPs
anp_sf <- st_read(ruta_anp)


# Filtrar las ANPs que están en la Península de Yucatán
estados_yucatan <- c("Yucatán", "Quintana Roo", "Campeche")  # Ajusta según los nombres en tu shapefile
anp_yucatan_sf <- anp_sf %>% filter(ESTADOS %in% estados_yucatan)

# Crear el mapa con la nueva capa
mapa4 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
  # Agregar los puntos de distribución de Creaseria
  geom_sf(data = puntos_sf, color = "red3", size = 0.5) +
  # Agregar el polígono de distribución de Creaseria
  geom_sf(data = poligono_sf, fill = "darkblue", color = "blue", alpha = 0.3) +
  # Agregar la capa de distribución de la IUCN
  geom_sf(data = iucn_sf, fill = "darkviolet", color = "violet", alpha = 0.2) +
  # Agregar la capa de ANPs de la Península de Yucatán
  geom_sf(data = anp_yucatan_sf, fill = "green", color = "darkgreen", alpha = 0.4) +
  # Añadir etiquetas y título
  labs(
    title = "Typhlatya mitchelli"
  ) +
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )

mapa4

# Especifica el nombre y la ubicación del archivo de salida
mapa_anp <- "mapa_typhlatya_mitchelli_anp.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo

# Guardar el mapa
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa4, width = 15, height = 8, dpi = 300)



######Typhlatya pearsei#########


# Leer el archivo Excel
fuentes_id <- read_excel("fuentes_id.xlsx")

# Crear el mapa de dispersión
fuentes_id_sp <- subset(fuentes_id, Especie == "Typhlatya pearsei")

# Eliminar filas con valores nulos en Latitud y Longitud
fuentes_id_typhlatya_pearsei <- fuentes_id_sp[complete.cases(fuentes_id_sp$Latitud, fuentes_id_sp$Longitud), ]

print(fuentes_id_typhlatya_pearsei)

# Convertir los datos de los puntos mapeados a un dataframe
puntos_df <- data.frame(Longitud = fuentes_id_typhlatya_pearsei$Longitud, Latitud = fuentes_id_typhlatya_pearsei$Latitud)

#AGREGAR POLIGONO DE DISTRIBUCION DE TYPHLATYA PEARSEI

# Convertir puntos_df a un objeto sf (asegúrate de que tenga columnas Longitud y Latitud)

puntos_sf <- st_as_sf(puntos_df, coords = c("Longitud", "Latitud"), crs = 4326)  # Asume CRS WGS84
# Calcular el Convex Hull (polígono mínimo que encierra todos los puntos)
poligono_sf <- puntos_sf %>% 
  st_union() %>%          # Unir todos los puntos en una geometría
  st_convex_hull()        # Calcular el Convex Hull

#AGREGAR CAPA DE DISTRIBUCIÓN DE LA IUCN DE TYPHLATYA CAMPECHEAE
# Cargar el shapefile de distribución de la IUCN
ruta_iucn <-  "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/IUCN/Typhlatya_pearsei/data_0.shp"
iucn_sf <- st_read(ruta_iucn)

#AGREGAR LA CAPA DE ANP's a este mapa 

# Cargar el shapefile de ANP's
ruta_anp <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/ANP/232_ANP_ITRF08_21102024.shp"

# Cargar el shapefile de ANPs
anp_sf <- st_read(ruta_anp)


# Filtrar las ANPs que están en la Península de Yucatán
estados_yucatan <- c("Yucatán", "Quintana Roo", "Campeche")  # Ajusta según los nombres en tu shapefile
anp_yucatan_sf <- anp_sf %>% filter(ESTADOS %in% estados_yucatan)

# Crear el mapa de dispersión
fuentes_id_sp <- subset(fuentes_id, Especie == "Typhlatya pearsei")

# Eliminar filas con valores nulos en Latitud y Longitud
fuentes_id_ophisternon <- fuentes_id_sp[complete.cases(fuentes_id_sp$Latitud, fuentes_id_sp$Longitud), ]

print(fuentes_id_typhlatya_pearsei)

# Convertir los datos de los puntos mapeados a un dataframe
puntos_df <- data.frame(Longitud = fuentes_id_typhlatya_pearsei$Longitud, Latitud = fuentes_id_typhlatya_pearsei$Latitud)

#AGREGAR POLIGONO DE DISTRIBUCION DE TYPHLATYA PEARSEI

# Convertir puntos_df a un objeto sf (asegúrate de que tenga columnas Longitud y Latitud)
puntos_sf <- st_as_sf(puntos_df, coords = c("Longitud", "Latitud"), crs = 4326)  # Asume CRS WGS84
# Calcular el Convex Hull (polígono mínimo que encierra todos los puntos)
poligono_sf <- puntos_sf %>% 
  st_union() %>%          # Unir todos los puntos en una geometría
  st_convex_hull()        # Calcular el Convex Hull


#AGREGAR CAPA DE DISTRIBUCIÓN DE LA IUCN DE CREASERIA MORLEYI
# Cargar el shapefile de distribución de la IUCN
ruta_iucn <-  "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/IUCN/Typhlatya_pearsei/data_0.shp"
iucn_sf <- st_read(ruta_iucn)


#AGREGAR LA CAPA DE ANP's a este mapa 

# Cargar el shapefile de ANP's
ruta_anp <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/ANP/232_ANP_ITRF08_21102024.shp"

# Cargar el shapefile de ANPs
anp_sf <- st_read(ruta_anp)


# Filtrar las ANPs que están en la Península de Yucatán
estados_yucatan <- c("Yucatán", "Quintana Roo", "Campeche")  # Ajusta según los nombres en tu shapefile
anp_yucatan_sf <- anp_sf %>% filter(ESTADOS %in% estados_yucatan)

# Crear el mapa con la nueva capa
mapa5 <- ggplot() +
  # Agregar los polígonos de los estados
  geom_sf(data = mapa_sf, fill = "burlywood", color = "burlywood4") +
  # Agregar los puntos de distribución de Creaseria
  geom_sf(data = puntos_sf, color = "red3", size = 0.5) +
  # Agregar el polígono de distribución de Creaseria
  geom_sf(data = poligono_sf, fill = "darkblue", color = "blue", alpha = 0.3) +
  # Agregar la capa de distribución de la IUCN
  geom_sf(data = iucn_sf, fill = "darkviolet", color = "violet", alpha = 0.2) +
  # Agregar la capa de ANPs de la Península de Yucatán
  geom_sf(data = anp_yucatan_sf, fill = "green", color = "darkgreen", alpha = 0.4) +
  # Añadir etiquetas y título
  labs(
    title = "Typhlatya pearsei"
  ) +
  theme_minimal()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(       # Agrega el marco
          color = "black",                 # Color del marco
          fill = NA,                       # Sin relleno
          linewidth = 1)      # Grosor del marco
  )

mapa5

# Especifica el nombre y la ubicación del archivo de salida
mapa_anp <- "mapa_typhlatya_pearsei_anp.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo

# Guardar el mapa
ggsave(filename = file.path(ubicacion_archivo, mapa_anp), plot = mapa5, width = 15, height = 8, dpi = 300)


#####Barbouria cubensis########## NO HAY ARCHIVO DE IUCN DE BARBOURIA CUBENSIS
  
# Obtener información sobre el archivo Shapefile

info_shapefile <- ogrInfo("C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/Portal_de_geoinformacion/Mapa_estatal/dest2019gw.shp")

# Imprimir la información para conocer el nombre de la capa
print(info_shapefile)

# Leer el archivo Shapefile
mapa_PY <- readOGR(dsn = "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/Portal_de_geoinformacion/Mapa_estatal/dest2019gw.shp",layer = "dest2019gw")

# Filtrar los datos para quedarte solo con los tres estados de interés
estados_interes <- c("Yucatan", "Quintana Roo", "Campeche")
mapa_PY <- mapa_PY[mapa_PY$NOM_ENT %in% estados_interes, ]

# Convertir a un data frame para ggplot2
mapa_df <- fortify(mapa_PY)


#DATOS DE Barbouria cubensis

install.packages("htmltools")
library(htmltools)
library(sp)
library(leaflet)
library(readxl)
library(ggplot2)
library(ggspatial)
library(rgdal)

# Leer el archivo Excel
fuentes_id <- read_excel("fuentes_id.xlsx")

# Crear el mapa de dispersión
fuentes_id_sp <- subset(fuentes_id, Especie == "Barbouria cubensis")

# Eliminar filas con valores nulos en Latitud y Longitud
fuentes_id_barbouria <- fuentes_id_sp[complete.cases(fuentes_id_sp$Latitud, fuentes_id_sp$Longitud), ]

print(fuentes_id_barbouria)

# Convertir los datos de los puntos mapeados a un dataframe
puntos_df <- data.frame(Longitud = fuentes_id_barbouria$Longitud, Latitud = fuentes_id_barbouria$Latitud)



#AGREGAR POLIGONO DE DISTRIBUCIÓN DE BARBOURIA CUBENSIS

# Calcular el Convex Hull alrededor de los puntos mapeados
convex_hull <- chull(puntos_df$Longitud, puntos_df$Latitud)

# Crear el polígono de distribución como un objeto SpatialPolygons
poligono_coords <- cbind(puntos_df$Longitud[convex_hull], puntos_df$Latitud[convex_hull])
poligono_sp <- SpatialPolygons(list(Polygons(list(Polygon(poligono_coords)), "poligono_distribucion")))

# Convertir a un data frame para ggplot2
poligono_df <- fortify(poligono_sp)# Puedo utilizar poligono_sp directamente sin convertir


# Crear el mapa base
mapa<- ggplot() +
  # Agregar los polígonos de los estados
  geom_polygon(data = mapa_df, aes(x = long, y = lat, group = group), fill = "lightgreen", color = "black") +
  # Agregar los datos de distribución de Barbouria cubensis
  geom_point(data = puntos_df, aes(x = Longitud, y = Latitud), color = "blue", size = 2) +
  # Agregar el polígono de distribución
  geom_polygon(data = poligono_sp, aes(x = long, y = lat, group = group), fill = "yellow", color = "blue", alpha = 0.3) +
  # Ajustar los límites del mapa
  xlim(-94.5, -81.5) +
  ylim(16.9, 22.9) +
  # Añadir etiquetas y título
  labs(x = "Longitud", y = "Latitud", title = "Polígono de Distribución de Barbouria cubensis") +
  # Tema
  theme_minimal()+
  annotation_scale(location = "br",pad_x = unit(3,"in"),pad_y =unit(1,"in"), width_hint= 0.25 )+ #Escala 
  annotation_north_arrow(location = "tl", which_north = "true", pad_x = unit(3,"in"),pad_y =unit(2,"in"),style=north_arrow_fancy_orienteering)#rosa de los vientos

mapa



# Especifica el nombre y la ubicación del archivo de salida
mapa_barbouria <- "mapa_barbouria.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo

# Exporta el gráfico como un archivo TIFF
ggsave(filename = file.path(ubicacion_archivo, mapa_barbouria), plot = mapa, width = 15, height = 8, dpi = 300)



#MAPA DE DISTRIBUCIÓN DE LA IUCN DE BARBOURIA CUBENSIS

#Mapa de la PY
mapa_PY <- readOGR(dsn = "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/Portal_de_geoinformacion/Mapa_estatal/dest2019gw.shp",layer = "dest2019gw")

# Filtrar los datos para quedarte solo con los tres estados de interés
estados_interes <- c("Yucatan", "Quintana Roo", "Campeche")
mapa_PY <- mapa_PY[mapa_PY$NOM_ENT %in% estados_interes, ]

# Convertir a un data frame para ggplot2
mapa_df <- fortify(mapa_PY)


#Mapa de la IUCN
mapa_IUCN <- readOGR(dsn = "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/IUCN/Barbouria_cubensis/data_0.shp",layer = "data_0")

# Convertir a un data frame para ggplot2
mapa_IUCN_typhlatya_pearsei <- fortify(mapa_IUCN)


mapa1<- ggplot() +
  # Agregar los polígonos de los estados
  geom_polygon(data = mapa_df, aes(x = long, y = lat, group = group), fill = "lightgreen", color = "black") +
  # Agregar el polígono de distribución
  geom_polygon(data = mapa_IUCN_typhlatya_pearsei, aes(x = long, y = lat, group = group), fill = "yellow", color = "blue") +
  # Ajustar los límites del mapa
  xlim(-94.5, -81.5) +
  ylim(16.9, 22.9) +
  # Añadir etiquetas y título
  labs(x = "Longitud", y = "Latitud", title = "Polígono de Distribución de Typhlatya pearsei de la IUCN") +
  # Tema
  theme_minimal()+
  annotation_scale(location = "br",pad_x = unit(3.9,"in"),pad_y =unit(1,"in"), width_hint= 0.25 )+ #Escala 
  annotation_north_arrow(location = "tl", which_north = "true", pad_x = unit(3,"in"),pad_y =unit(2,"in"),style=north_arrow_fancy_orienteering)#rosa de los vientos

mapa1

# Especifica el nombre y la ubicación del archivo de salida
mapa1 <- "mapa_IUCN_typhlatya_pearsei.tiff"  # Nombre del archivo TIFF
ubicacion_archivo <- "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/imagenes_mapas/"  # Ruta donde deseas guardar el archivo

# Exporta el gráfico como un archivo TIFF
ggsave(filename = file.path(ubicacion_archivo, mapa1), width = 15, height = 8, dpi = 300)

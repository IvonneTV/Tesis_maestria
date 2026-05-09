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



# Obtener información sobre el archivo Shapefile
info_shapefile <- ogrInfo("C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/Portal_de_geoinformacion/Mapa_estatal/dest2019gw.shp")

# Imprimir la información para conocer el nombre de la capa
print(info_shapefile)

# Leer el archivo Shapefile
datos_shapefile <- readOGR(dsn = "C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Datos_mapas/Portal_de_geoinformacion/Mapa_estatal/dest2019gw.shp",layer = "dest2019gw")


# Filtrar los datos para quedarte solo con los tres estados de interés
estados_interes <- c("Yucatan", "Quintana Roo", "Campeche")
mapa_PY <- subset(datos_shapefile, NOM_ENT %in% estados_interes)

# Visualizar el mapa filtrado
plot(mapa_PY)



#DATOS DE TYPHLIASINA

install.packages("htmltools")
library(htmltools)
library(sp)
library(leaflet)

# Leer el archivo Excel
fuentes_id <- read_excel("fuentes_id.xlsx")

# Crear el mapa de dispersión
fuentes_id_sp <- subset(fuentes_id, Especie == "Typhliasina pearsei")

# Eliminar filas con valores nulos en Latitud y Longitud
fuentes_id_typhliasina <- fuentes_id_sp[complete.cases(fuentes_id_sp$Latitud, fuentes_id_sp$Longitud), ]

print(fuentes_id_typhliasina)


# Visualizar el mapa_PY con los datos de Typhliasina
leaflet() %>%
  addTiles() %>%
  addPolygons(data = mapa_PY) %>%
  addCircleMarkers(data = fuentes_id_typhliasina, lng = ~Longitud, lat = ~Latitud, radius = 3, color = "red", fillOpacity = 0.8)


#CALCULAR POLIGONO DE DISTRIBUCIÓN
#1 OPCIÓN

# Calcular el Convex Hull alrededor de los puntos mapeados
convex_hull <- chull(fuentes_id_typhliasina$Longitud, fuentes_id_typhliasina$Latitud)

# Crear el polígono de distribución como un objeto SpatialPolygons
poligono_coords <- cbind(fuentes_id_typhliasina$Longitud[convex_hull], fuentes_id_typhliasina$Latitud[convex_hull])
poligono_sp <- SpatialPolygons(list(Polygons(list(Polygon(poligono_coords)), "poligono_distribucion")))

# Visualizar el polígono de distribución junto con los puntos mapeados
leaflet() %>%
  addTiles() %>%
  addPolygons(data = poligono_sp, fillColor = "yellow", fillOpacity = 0.2) %>%
  addCircleMarkers(data = fuentes_id_typhliasina, lng = ~Longitud, lat = ~Latitud, radius = 3, color = "green", fillOpacity = 0.8)

#2 OPCION

# Visualizar el mapa con Leaflet
leaflet() %>%
  addTiles() %>%
  addPolygons(data = poligono_sp, fillColor = "blue", fillOpacity = 0.2) %>%
  addPolygons(data = mapa_PY, color = "black") %>%
  addCircleMarkers(data = fuentes_id_typhliasina, lng = ~Longitud, lat = ~Latitud, radius = 3, color = "red", fillOpacity = 0.8)


#3 OPCION --GANADOR-- #CALCULAR POLIGONO DE DISTRIBUCIÓN EN EL MAPA_PY

# Calcular el Convex Hull alrededor de los puntos mapeados
convex_hull <- chull(fuentes_id_typhliasina$Longitud, fuentes_id_typhliasina$Latitud)

# Crear el polígono de distribución como un objeto SpatialPolygons
poligono_coords <- cbind(fuentes_id_typhliasina$Longitud[convex_hull], fuentes_id_typhliasina$Latitud[convex_hull])
poligono_sp <- SpatialPolygons(list(Polygons(list(Polygon(poligono_coords)), "poligono_distribucion")))

# Visualizar el mapa con el polígono de distribución y los polígonos de los estados
plot(mapa_PY, col = "lightgreen", xlim = c(-89, -86), ylim = c(17.9, 22), axes = FALSE)  # Mostrar el mapa con los polígonos de los estados y ajustar límites
plot(poligono_sp, add = TRUE, border = "yellow", col = "yellow" , lwd = 2)  # Agregar el polígono de distribución al mapa y colorearlo de amarillo
points(fuentes_id_typhliasina$Longitud, fuentes_id_typhliasina$Latitud, col = "blue", pch = 16, cex = 1.5)  # Agregar los puntos mapeados

library(maptools)
library(sp)
library(mapdata)
library(mapplots)

# Agregar marco
box()
# Agregar marco con grados
map.grid(nx = 2, ny = 2, col = "black", lty = "solid", lwd = 1, lat = TRUE, lon = TRUE, tick = TRUE)

# Agregar escala
map.scale(x = -90, y = 20, relwidth = 1, length = 50, units = "km", metric = TRUE)

# Agregar simbología
legend("left", legend = "Typhliasina pearsei", pch = 16, col = "blue", cex = 0.5)

# Agregar rosa de los vientos
map.compass(style = 3, x = -88.8, y = 21.8, size = 0.1, col = "black")

# Agregar título
title(main = "Distribución de Typhliasina pearsei en la PY", font.main = 1, cex.main = 1.5)

#-------------------------------------

library(ggplot2)
library(sf)
library(rgeos)

# Convertir los datos del polígono de distribución a un dataframe
poligono_df <- fortify(poligono_sp)

# Convertir los datos de los puntos mapeados a un dataframe
puntos_df <- data.frame(Longitud = fuentes_id_typhliasina$Longitud, Latitud = fuentes_id_typhliasina$Latitud)

# Convertir los datos del mapa_PY a un dataframe
mapa_df <- fortify(proyeccion_mapa)

# Crear el gráfico base con ggplot2
ggplot() +
  # Agregar el polígono de distribución
  geom_polygon(data = poligono_df, aes(x = long, y = lat, group = group), fill = "yellow", color = "blue", size = 1) +
  # Agregar los puntos mapeados
  geom_point(data = puntos_df, aes(x = Longitud, y = Latitud), color = "red", size = 2) +
  # Agregar los polígonos de los estados del mapa_PY
  geom_polygon(data = mapa_df, aes(x = long, y = lat, group = group), fill = NA, color = "black", size = 0.5) +
  # Ajustar etiquetas de los ejes
  labs(x = "Longitud", y = "Latitud") +
  # Añadir título
  ggtitle("Distribución de Typhliasina pearsei en la Península de Yucatán") +
  # Añadir temas de apariencia
  theme_minimal()
#-------------------------

# Reprojectar los datos a la misma proyección
poligono_sp <- spTransform(poligono_sp, CRS(proj4string(proyeccion_mapa)))

# Simplificar la geometría de los polígonos
poligono_sp <- gSimplify(poligono_sp, tol = 0.01)

# Convertir los datos del polígono de distribución a un dataframe
poligono_df <- fortify(poligono_sp)

# Convertir los datos de los puntos mapeados a un dataframe
puntos_df <- data.frame(Longitud = fuentes_id_typhliasina$Longitud, Latitud = fuentes_id_typhliasina$Latitud)

# Convertir los datos del mapa_PY a un dataframe
mapa_df <- fortify(proyeccion_mapa)

# Crear el gráfico base con ggplot2
ggplot() +
  # Agregar el polígono de distribución
  geom_polygon(data = poligono_df, aes(x = long, y = lat, group = group), fill = "yellow", color = "blue", size = 1) +
  # Agregar los puntos mapeados
  geom_point(data = puntos_df, aes(x = Longitud, y = Latitud), color = "red", size = 2) +
  # Agregar los polígonos de los estados del mapa_PY
  geom_polygon(data = mapa_df, aes(x = long, y = lat, group = group), fill = NA, color = "black", size = 0.5) +
  # Ajustar etiquetas de los ejes
  labs(x = "Longitud", y = "Latitud") +
  # Añadir título
  ggtitle("Distribución de Typhliasina pearsei en la Península de Yucatán") +
  # Añadir temas de apariencia
  theme_minimal()

# Definir la proyección de mapa_PY
proj4string(proyeccion_mapa) <- CRS("+proj=longlat +datum=WGS84")

# Reproyectar poligono_sp al sistema de coordenadas de mapa_PY
poligono_sp <- spTransform(poligono_sp, CRS(proj4string(proyeccion_mapa)))

#--------------

# Cargar el paquete sf si no está instalado
if (!requireNamespace("sf", quietly = TRUE)) {
  install.packages("sf")
}
library(sf)

# Obtener la proyección de mapa_PY
proyeccion_mapa <- st_crs(mapa_PY)

# Imprimir la proyección
print(proyeccion_mapa)

#---------------Observar si estaban dentro de los límites---------------------------------------------
# Obtener los límites geográficos del objeto SpatialPolygonsDataFrame
limites_geo <- bbox(mapa_PY)

# Verificar si las coordenadas de Typhliasina pearsei están dentro de los límites geográficos
coordenadas_typhliasina <- fuentes_id_typhliasina[, c("Longitud", "Latitud")]
coordenadas_dentro_limites <- coordenadas_typhliasina$Longitud >= limites_geo[1] & 
  coordenadas_typhliasina$Longitud <= limites_geo[3] &
  coordenadas_typhliasina$Latitud >= limites_geo[2] &
  coordenadas_typhliasina$Latitud <= limites_geo[4]


# Mostrar el resultado
print(coordenadas_dentro_limites)

#-----------------------------------------------------------------------------------------------------------



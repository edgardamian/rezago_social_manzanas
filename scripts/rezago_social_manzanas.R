#extraccion de datos de los agebs

library(tidyverse)
library(sf)
library(mapview)
library(leafsync)
library(gtools)
library(foreign)
library(writexl)
library(MESS)
library(readxl)
library(fs)
############################# MANZANAS Y AGBEs ##########################
dir_tree()


manzanas_todas<-st_read("datos/MANZANAS.gpkg") # datos censanes a nivel manzana
agebs<-st_read("datos/AGEBS.gpkg")  # datos censanes a nivel ageb


# variables de interes del censo 2020
vars <- c(
  "Porcentaje.de.poblacion.de.15.anos.y.mas.analfabeta",                                                       
  "Porcentaje.de.poblacion.de.6.a.11.anos.que.no.asiste.a.la.escuela",                                          
  "Porcentaje.de.poblacion.de.15.anos.y.mas.con.educacion.basica.incompleta",                                   
  "Porcentaje.de.poblacion.sin.afiliacion.a.servicios.de.salud",                                                
  "Porcentaje.de.viviendas.particulares.habitadas.con.piso.de.tierra",                                          
  "Porcentaje.de.viviendas.particulares.habitadas.que.no.disponen.de.excusado.o.sanitario",                   
  "Porcentaje.de.viviendas.particulares.habitadas.que.no.disponen.de.agua.entubada.en.el.ambito.de.la.vivienda",
  "Porcentaje.de.viviendas.particulares.habitadas.que.no.disponen.de.drenaje",                                  
  "Porcentaje.de.viviendas.particulares.habitadas.que.no.disponen.de.energia.electrica",                        
  "Porcentaje.de.viviendas.particulares.habitadas.que.no.disponen.de.lavadora",                                 
  "Porcentaje.de.viviendas.particulares.habitadas.que.no.disponen.de.refrigerador" 
)

manzanas_filtradas<-manzanas_todas %>% 
      filter(!if_all(all_of(vars), is.na))

# 1. Asegurate de que ambas capas esten en la misma proyeccion
st_crs(manzanas_filtradas)
st_crs(agebs)

# 3. Hacer la interseccion espacial (agrega atributos de agebs a manzanas)
manzanas_joined <- st_join(manzanas_filtradas, agebs %>% select(all_of(vars)), left = TRUE)

# 2. Union espacial: asigna a cada manzana los valores del ageb en que cae
manzanas_joined <- st_join(manzanas_filtradas, agebs %>% select(all_of(vars)), left = TRUE, suffix = c("", "_ageb"))

# 3. Imputar solo los NA por columna (manteniendo los valores existentes)
for (var in vars) {
  ageb_var <- paste0(var, "_ageb")
  manzanas_joined[[var]] <- if_else(
    is.na(manzanas_joined[[var]]),
    manzanas_joined[[ageb_var]],
    manzanas_joined[[var]]
  )
}

# 4. Eliminar columnas auxiliares con sufijo _ageb
manzanas_final <- manzanas_joined %>%
  select(-ends_with("_ageb"))



################################################################################
############################ OTRAS IMPUTACIONES ################################
################################################################################

# trabajar con manzanas_final
library(mice)

vars_imputar <- c(
  "Porcentaje.de.poblacion.de.15.anos.y.mas.analfabeta",                                                       
  "Porcentaje.de.poblacion.de.6.a.11.anos.que.no.asiste.a.la.escuela",                                          
  "Porcentaje.de.poblacion.de.15.anos.y.mas.con.educacion.basica.incompleta",                                   
  "Porcentaje.de.poblacion.sin.afiliacion.a.servicios.de.salud",                                                
  "Porcentaje.de.viviendas.particulares.habitadas.con.piso.de.tierra",                                          
  "Porcentaje.de.viviendas.particulares.habitadas.que.no.disponen.de.excusado.o.sanitario",                   
  "Porcentaje.de.viviendas.particulares.habitadas.que.no.disponen.de.agua.entubada.en.el.ambito.de.la.vivienda",
  "Porcentaje.de.viviendas.particulares.habitadas.que.no.disponen.de.drenaje",                                  
  "Porcentaje.de.viviendas.particulares.habitadas.que.no.disponen.de.energia.electrica",                        
  "Porcentaje.de.viviendas.particulares.habitadas.que.no.disponen.de.lavadora",                                 
  "Porcentaje.de.viviendas.particulares.habitadas.que.no.disponen.de.refrigerador" 
)

# dim(manzanas_final)
# muestra <- manzanas_final %>% 
#   slice_sample(n = 10)
# dput(muestra)

datos_para_imputar <- manzanas_final %>% 
  st_drop_geometry() %>% 
  select(all_of(vars_imputar))

# Imputacion con metodo predictivo lineal
imputacion <- mice(datos_para_imputar, method = "pmm", m = 1, printFlag = FALSE)

# Extraer la base imputada
datos_imputados <- complete(imputacion, 1)

# Crear una copia del objeto espacial original
manzanas_imputadas <- manzanas_final

# Reemplazar columnas con sus versiones imputadas
manzanas_imputadas <- manzanas_imputadas %>%
  mutate(across(all_of(vars_imputar), ~ datos_imputados[[cur_column()]]))


manzanas_imputadas %>%
  st_drop_geometry() %>% 
  summarise(across(all_of(vars_imputar), ~ any(is.na(.))))

manzanas_imputadas %>%
  st_drop_geometry() %>% 
  summarise(across(all_of(vars_imputar), ~ sum(is.na(.))))


######################## aplicar pca ###########################################
manzanas_imputadas %>%
  st_drop_geometry() %>%
  select(all_of(vars_imputar)) %>%
  summarise(across(everything(), ~ var(., na.rm = TRUE)))

pca <- manzanas_imputadas %>%
  st_drop_geometry() %>%
  select(all_of(vars_imputar)) %>%
  prcomp(scale. = TRUE)


pc_scores <- pca$x

# Extraer el primer componente como indice
indice_rezago <- pc_scores[, 1]


manzanas_imputadas$indice <- indice_rezago


manzanas_imputadas$Grado <- cut(manzanas_imputadas$indice,
                         breaks = BAMMtools::getJenksBreaks(manzanas_imputadas$indice,
                                                            6),
                         labels = c('Muy bajo',
                                    'Bajo',
                                    'Medio',
                                    'Alto',
                                    'Muy alto'),
                         include.lowest = T)



st_write(manzanas_imputadas, "indice_manzanas/manzanas_irs.geojson", delete_layer = TRUE)

mapview(manzanas_imputadas, zcol="Grado")

####################### agebs irs ##############################################

# datos.agebs <- read_excel("D:/bitacora_investigacion/2025/3_TRIMESTRE/3T_ATLAS/AGEBS/irs/GRS_AGEB_urbana_2020.xlsx", sheet = "Hoja1") #CAMBIAR AQUI
# agebs.final<-left_join(agebs, datos.agebs, by=c("Clave.geoestadistica"="Clave de la AGEB"))
# st_write(agebs.final, "D:/bitacora_investigacion/2025/3_TRIMESTRE/3T_ATLAS/IRS/agebs_irs.gpkg", delete_layer = TRUE)






#### GAM 1 ####
###############

library(mgcv)
library(readr)
library(stargazer)
library(openxlsx)
library(spdep)
library(viridis)
library(tidyverse)


library(dplyr)


################## Confirmar que RData está en la carpeta

#getwd()             
#setwd("C:/Users/WINDOWS/Documents/MAD/PROFUNDIZACIÓN/DATOS_TESIS/MODELOS")   
load("Nurgie.RData")

###################


# Partición de train y test
train_data <- dataSar %>% filter(Anio >= 2010 & Anio <= 2018)
test_data <- dataSar %>% filter(Anio >= 2019 & Anio <= 2022)

modelo1 <- gam(
  log(Ha_Bosque_Deforestado + 1) ~
    s(Longitud, Latitud, k = 40) +
    Indice_Cuidado_Ambiental + Indice_Ecosistemas + Indice_Adaptabilidad +
    Porcentaje_AguasR_Tratadas + Vida_Util_Disposicion_RS +
    Personas_Afectadas_Desastres + Personas_Fallecidas_Desastres +
    Viviendas_Destruidas_Desastres + Viviendas_Averiadas_Desastres +
    Tasa_Homicidios + Tasa_Extorsiones + Tasa_Secuestros +
    Tasa_Lesiones_Personales + Tasa_Hurtos + Indice_Pobreza +
    Indice_Salud + Indice_Educacion + Indice_Pobreza_Multidimensional +
    IRCA + Cobertura_Educacion_Superior + Indice_Gobernanza +
    Indice_Fortaleza_Institucional + Indice_Participacion_Ciudadana +
    Actualizacion_Catastro_Urbano + Actualizacion_Catastro_Rural +
    Tipo_Disposicion_Final_RS + Pertenencia_Asociacion_Municipios +
    Recaudo_Impuesto_Predial + Participacion_Recursos_Publicos +
    Indice_Productividad_Economica + Indice_Competitividad +
    Indice_Complementariedad_Economica + Valor_Agregado_sin_Extractivas,
  data   = train_data,
  method = "GCV.Cp")


plot(modelo1)
summary(modelo1)


# Predicciones y métricas en TRAIN
train_data <- train_data %>%
  mutate(
    pred_log   = predict(modelo1, newdata = .),
    pred_gam   = expm1(pred_log),                  # retransformar
    y_true     = Ha_Bosque_Deforestado
  )

mse_train  <- mean((train_data$y_true - train_data$pred_gam)^2)
rmse_train <- sqrt(mse_train)
mae_train  <- mean(abs(train_data$y_true - train_data$pred_gam))
r2_train   <- cor(train_data$y_true, train_data$pred_gam)^2



# Predicciones y métricas en TEST
test_data <- test_data %>%
  mutate(
    pred_log = predict(modelo1, newdata = .),
    pred_gam = expm1(pred_log),
    y_true   = Ha_Bosque_Deforestado
  )

mse_test  <- mean((test_data$y_true - test_data$pred_gam)^2)
rmse_test <- sqrt(mse_test)
mae_test  <- mean(abs(test_data$y_true - test_data$pred_gam))
r2_test   <- cor(test_data$y_true, test_data$pred_gam)^2



# Resultados

cat("=== MÉTRICAS TRAIN ===\n",
    sprintf("MSE:   %.4f\n", mse_train),
    sprintf("RMSE:  %.4f\n", rmse_train),
    sprintf("MAE:   %.4f\n", mae_train),
    sprintf("R²:    %.4f\n\n", r2_train)
)

cat("=== MÉTRICAS TEST ===\n",
    sprintf("MSE:   %.4f\n", mse_test),
    sprintf("RMSE:  %.4f\n", rmse_test),
    sprintf("MAE:   %.4f\n", mae_test),
    sprintf("R²:    %.4f\n", r2_test)
)



# Generar Curvas de Nivel

# representación tridimensional de la parte espacial suavizada

vis.gam(modelo1, 
        view=c("Longitud","Latitud"),
        type="response",
        ticktype = "detailed",
        theta=120,phi=30)



####################################### INICIO: Podría funcionar mejor la visualización de las curvas de nivel

vis.gam(modelo1,
        view     = c("Longitud","Latitud"),
        type     = "response",
        plot.type= "contour",
        n.grid   = 100,
        color    = "topo",       # paleta opcional
        ticktype = "detailed")

######################################## FIN




# Diagnósticos básicos
qq.gam(modelo1, rep=100, level=0.99, pch=19, cex=.2)
par(mfrow=c(2,2))
gam.check(modelo1)


# Generar un grid regular sobre el dominio de estudio
df_sf <- st_as_sf(dataSar, coords = c("Longitud","Latitud"), crs = st_crs(municipios))
bbox <- st_bbox(df_sf)  # Limites del dataframe original de puntos
grd <- expand.grid(
  Longitud= seq(bbox["xmin"], bbox["xmax"], by = 0.02),
  Latitud = seq(bbox["ymin"], bbox["ymax"], by = 0.02))

# Convertir el grid a un objeto sf
grd_sf <- st_as_sf(grd, coords = c("Longitud","Latitud"), crs = st_crs(municipios))



# Suponiendo que tienes un modelo GAM llamado "modelo_gam"

grd_sf <- grd_sf %>% 
  mutate(Indice_Cuidado_Ambiental=1,
         Indice_Ecosistemas=1,
         Indice_Adaptabilidad=1,
         Porcentaje_AguasR_Tratadas=1,
         Vida_Util_Disposicion_RS=1,
         Personas_Afectadas_Desastres=1,
         Personas_Fallecidas_Desastres=1,
         Viviendas_Destruidas_Desastres=1,
         Viviendas_Averiadas_Desastres=1,
         Tasa_Homicidios=1,
         Tasa_Extorsiones=1,
         Tasa_Secuestros=1,
         Tasa_Lesiones_Personales=1,
         Tasa_Hurtos=1,
         Indice_Pobreza=1,
         Indice_Educacion=1,
         Indice_Salud=1,
         Indice_Pobreza_Multidimensional=1,
         IRCA=1,
         Cobertura_Educacion_Superior=1,
         Indice_Gobernanza=1,
         Indice_Fortaleza_Institucional=1,
         Indice_Participacion_Ciudadana=1,
         Actualizacion_Catastro_Urbano=1,
         Actualizacion_Catastro_Rural=1,
         Tipo_Disposicion_Final_RS=1,
         Pertenencia_Asociacion_Municipios=1,
         Recaudo_Impuesto_Predial=1,
         Participacion_Recursos_Publicos=1,
         Indice_Productividad_Economica=1,
         Indice_Competitividad=1,
         Indice_Complementariedad_Economica=1,
         Valor_Agregado_sin_Extractivas=1,
         Longitud=st_coordinates(grd_sf)[,1],
         Latitud=st_coordinates(grd_sf)[,2])




# Predecir sobre el grid y filtrar dentro de la región

##Muy demorado
## Tomate un cafC)

grd_sf$predicted_HA <- predict(modelo1, newdata = grd_sf, type = "response")

grd_sf1 <- apply(st_intersects(grd_sf, municipios),1,any)

grd_sf1 <- grd_sf[grd_sf1,]




library(ggplot2)
library(ggspatial)
library(sf)
library(RColorBrewer)



Colores <- c("#2A83BF", "#A2D7AB", "#FDF283", "#FDC173", "#EA5948", "#BC141A")

cn_gam1 <- ggplot() + 
  # Mosaico de predicciones continuo
  geom_tile(
    data = grd_sf1,
    aes(
      x    = st_coordinates(grd_sf1)[,1],
      y    = st_coordinates(grd_sf1)[,2],
      fill = predicted_HA
    )
  ) +
  # Límites municipales
  geom_sf(data = municipios, fill = NA, color = "black", size = 0.3) +
  # Escala de color (continua)
  scale_fill_gradientn(colors = colores) +
  # Rosa de los vientos y barra de escala
  annotation_scale(location = "tl", bar_cols = c("grey60", "white")) +
  annotation_north_arrow(
    location       = "bl",
    which_north    = "true",
    style          = north_arrow_nautical(
      fill     = c("grey40", "white"),
      line_col = "grey20"
    )
  ) +
  # Etiquetas y tema
  labs(
    title = "Curvas de nivel de predicción (GAM 1)",
    x     = "Longitud",
    y     = "Latitud"
  ) +
  coord_sf() +
  theme_minimal(base_size = 14) +
  theme(
    plot.title      = element_text(hjust = 0.5, face = "bold"),
    legend.position.inside = c(0.85, 0.3)
  )

cn_gam1


#ggsave("cn_gam1.png", plot = cn_gam1, width = 7, height = 5, dpi = 300)













#### GAM 2 ####
###############

library(mgcv)
library(tidyverse)

load("Nurgie.RData")

train_data2 <- dataSar %>% filter(Anio >= 2010 & Anio <= 2018)
test_data2 <- dataSar %>% filter(Anio >= 2019 & Anio <= 2022)

# Mismas variables del SARAR_1, solo cambia k

modelo2 = gam(log(Ha_Bosque_Deforestado+1)~s(Longitud,Latitud, k=140)+Indice_Cuidado_Ambiental+
                Indice_Ecosistemas+Indice_Adaptabilidad+Porcentaje_AguasR_Tratadas+
                Vida_Util_Disposicion_RS+Personas_Afectadas_Desastres+
                Personas_Fallecidas_Desastres+Viviendas_Destruidas_Desastres+
                Viviendas_Averiadas_Desastres+Tasa_Homicidios+Tasa_Extorsiones+
                Tasa_Secuestros+Tasa_Lesiones_Personales+Tasa_Hurtos+Indice_Pobreza+
                Indice_Salud+Indice_Educacion+Indice_Pobreza_Multidimensional+IRCA+
                Cobertura_Educacion_Superior+Indice_Gobernanza+Indice_Fortaleza_Institucional+
                Indice_Participacion_Ciudadana+Actualizacion_Catastro_Urbano+
                Actualizacion_Catastro_Rural+Tipo_Disposicion_Final_RS+
                Pertenencia_Asociacion_Municipios+Recaudo_Impuesto_Predial+
                Participacion_Recursos_Publicos+Indice_Productividad_Economica+
                Indice_Competitividad+Indice_Complementariedad_Economica+
                Valor_Agregado_sin_Extractivas, data=train_data2)


plot(modelo2)
summary(modelo2)
#gam.check(modelo2)


# Predicciones en Test (escala original)

# Predicciones y métricas en TRAIN
train_data2 <- train_data2 %>%
  mutate(
    pred_log   = predict(modelo2, newdata = .),
    pred_gam   = expm1(pred_log),                  # retransformar
    y_true     = Ha_Bosque_Deforestado
  )

mse_train  <- mean((train_data2$y_true - train_data2$pred_gam)^2)
rmse_train <- sqrt(mse_train)
mae_train  <- mean(abs(train_data2$y_true - train_data2$pred_gam))
r2_train   <- cor(train_data2$y_true, train_data2$pred_gam)^2



# Predicciones y métricas en TEST
test_data2 <- test_data2 %>%
  mutate(
    pred_log = predict(modelo2, newdata = .),
    pred_gam = expm1(pred_log),
    y_true   = Ha_Bosque_Deforestado
  )

mse_test  <- mean((test_data2$y_true - test_data2$pred_gam)^2)
rmse_test <- sqrt(mse_test)
mae_test  <- mean(abs(test_data2$y_true - test_data2$pred_gam))
r2_test   <- cor(test_data2$y_true, test_data2$pred_gam)^2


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



vis.gam(modelo2, view=c("Longitud","Latitud"),
        color = "terrain",
        type="response",ticktype = "detailed",theta=120,phi=30)

qq.gam(modelo2,rep=100,level=0.99,pch=19,cex=.2)
par(mfrow=c(2,2))
gam.check(modelo2)


df_sf2 <- st_as_sf(dataSar, coords = c("Longitud","Latitud"), crs = st_crs(municipios))


bbox2 <- st_bbox(df_sf2)  # Limites del dataframe original de puntos
grd2 <- expand.grid(Longitud= seq(bbox2["xmin"], bbox2["xmax"], by = 0.02),
                   Latitud = seq(bbox2["ymin"], bbox2["ymax"], by = 0.02))



# Convertir el grid a un objeto sf
grd_sf2 <- st_as_sf(grd2, coords = c("Longitud","Latitud"), crs = st_crs(municipios))


# Suponiendo que tienes un modelo GAM llamado "modelo_gam"

grd_sf2 <- grd_sf2 %>% 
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


### Muy demorado
## Tomate un cafC)
grd_sf2$predicted_HA <- predict(modelo2, newdata = grd_sf, type = "response")


grd_sf1 <- apply(st_intersects(grd_sf2, municipios),1,any)

grd_sf1 <- grd_sf2[grd_sf1,]

colores <- c("#2A83BF", "#A2D7AB", "#FDF283", "#FDC173", "#EA5948", "#BC141A")


p2 <- ggplot() +
  geom_tile(data = grd_sf1, aes(x = st_coordinates(grd_sf1)[,1], 
                                y = st_coordinates(grd_sf1)[,2], 
                                fill = predicted_HA)) +
  geom_sf(data = municipios, fill = NA, color = "black") +  # Mapa base de la regiC3n
  scale_fill_gradientn(colors = colores) +  # Etiquetas personalizadas
  labs(fill ="Ha Deforestadas") +
  theme_minimal() +
  coord_sf()+ggspatial::annotation_scale(
    location = "tl",
    bar_cols = c("grey60", "white")
  ) +
  ggspatial::annotation_north_arrow(
    location = "bl", which_north = "true",
    pad_x = unit(0, "in"), pad_y = unit(0, "in"),
    style = ggspatial::north_arrow_nautical(
      fill = c("grey40", "white"),
      line_col = "grey20"
    )
  )+
  xlab("Longitud")+
  ylab("Latitud")

#p2

ggsave("MapaCurvasNivel2.pdf", p2, dpi=320)





############ PRUEBA MAPA ############
#####################################


# --- librerías para el mapa ---
library(sf)
library(ggplot2)
library(ggspatial)   # annotation_scale / annotation_north_arrow
library(dplyr)
library(scales)

# 1) Consolidar predicciones (ej.: promedio 2019–2022 por municipio)
pred_test_muni <- test_data2 %>%
  select(Codigo_DIVIPOLA, Anio, pred_gam) %>%
  group_by(Codigo_DIVIPOLA) %>%
  summarise(pred_gam_mean = mean(pred_gam, na.rm = TRUE), .groups = "drop")

# Si los IDs no son del mismo tipo, igualar clases:
pred_test_muni <- pred_test_muni %>% mutate(Codigo_DIVIPOLA = as.character(Codigo_DIVIPOLA))
municipios <- municipios %>% mutate(MPIO_CDPMP = as.character(MPIO_CDPMP))

# 2) Unir a la geometría municipal
muni_pred <- municipios %>%
  left_join(pred_test_muni, by = c("MPIO_CDPMP" = "Codigo_DIVIPOLA"))

# 3) Mapa (coroplético) de predicciones GAM en TEST (2019–2022, promedio)
mid_point <- mean(muni_pred$pred_gam_mean, na.rm = TRUE)
max_val <- max(muni_pred$pred_gam_mean, na.rm = TRUE)

map_gam_test <- ggplot(muni_pred) +
  geom_sf(aes(fill = pred_gam_mean), color = NA) +
  geom_sf(fill = NA, color = "gray20", size = 0.1) +
  scale_fill_viridis_c(
    option = "H",
    trans = "log1p",  # maneja asimetría (log(1+x))
    labels = label_number(big.mark = ","),
    name = "Ha deforestadas"
  ) +
  annotation_scale(location = "bl", bar_cols = c("grey60", "white"), style = "bar") +
  annotation_north_arrow(location = "tr", which_north = "true",
                         style = north_arrow_fancy_orienteering) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title   = element_text(hjust = 0.5, face = "bold"),
    legend.position = "right",
    legend.key.height = unit(0.6, "cm"),
    legend.key.width  = unit(0.35, "cm")
  )

map_gam_test

ggsave("map_gam_test.png", plot = map_gam_test, width = 9.7, height = 7.2, dpi = 300)









